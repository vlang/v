module http1

import compress.gzip as vgzip
import os
import strings
import time

struct CacheRequest {
	rel string
	raw string
}

fn cache_request(rel string, extra string) CacheRequest {
	return CacheRequest{rel, 'GET /${rel} HTTP/1.1\r\nHost: x\r\n${extra}\r\n'}
}

// again readies c, which keeps its file cache, for the next request.
fn again(mut c Ctx, req CacheRequest) {
	buf := request_bytes(req.raw)
	mut f := Frame{}
	n := frame(buf, mut f, Limits{}) or { panic(err) }
	c.out.clear()
	parse_head(buf, f.head_end, mut c.head) or { panic(err) }
	c.begin(view(buf, 0, n))
}

// static_get parses the request afresh and borrows the response until the next request.
fn static_get(mut c Ctx, dir string, req CacheRequest) string {
	again(mut c, req)
	c.static_file(dir, req.rel, precompressed: true)
	return str_view(c.out, 0, c.out.len)
}

fn cache_dir(name string) string {
	dir := os.join_path(os.temp_dir(), 'viltrum-fcache-${name}-${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// Set whole-second timestamps explicitly so rewrites work even on coarse filesystems.
fn write_cache_file(path string, data string, stamp i64) {
	os.write_file(path, data) or { panic(err) }
	os.utime(path, stamp, stamp) or { panic(err) }
}

// settle waits until a copy of what was just written may be kept (file_settle_ns).
fn settle() {
	time.sleep(30 * time.millisecond)
}

// A program that writes a file in place, in steps that leave its size and its times as they
// were, never leaves a half-written copy behind: whatever is on disk is what goes out.
fn test_writes_within_a_clock_tick() {
	dir := cache_dir('tick')
	defer {
		os.rmdir_all(dir) or {}
	}
	p := os.join_path(dir, 'a.txt')
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: 4096}
	for i in 0 .. 300 {
		text := '${i:04}'
		os.write_file(p, text) or { panic(err) }
		assert static_get(mut c, dir, cache_request('a.txt', '')).ends_with(text)
	}
	mut info := C.viltrum_file_info{}
	info.ctime = 1000
	info.ctime_ns = 5
	at := i64(1000) * 1_000_000_000 + 5
	assert !settled(&info, at) && !settled(&info, at + file_settle_ns - 1)
	assert !settled(&info, at - 3_600_000_000_000) // the clock was set back
	assert settled(&info, at + file_settle_ns)
	info.ctime_ns = 0 // as on a filesystem that keeps whole seconds
	assert !settled(&info, at + 1_900_000_000) && settled(&info, at + 2_000_000_000)
}

// Cached copies follow the disk: a rewrite of the same size, a file replaced by
// another with the same size and mtime, a deleted file, a replaced .br copy.
fn test_cache_follows_the_disk() {
	dir := cache_dir('follow')
	defer {
		os.rmdir_all(dir) or {}
	}
	p := os.join_path(dir, 'a.txt')
	br := p + '.br'
	plain := cache_request('a.txt', '')
	ranged := cache_request('a.txt', 'Range: bytes=1-2\r\n')
	compressed := cache_request('a.txt', 'Accept-Encoding: br\r\n')
	initial := i64(1_700_000_000)
	updated := initial + 2
	write_cache_file(p, 'aaaa', initial)
	settle()
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: 4096}
	assert static_get(mut c, dir, plain).ends_with('\r\n\r\naaaa')
	assert static_get(mut c, dir, plain).ends_with('\r\n\r\naaaa')
	assert static_get(mut c, dir, ranged).ends_with('\r\n\r\naa')
	$if !windows {
		assert c.fcache.len == 1
	}
	write_cache_file(p, 'bbbb', updated)
	settle()
	assert static_get(mut c, dir, plain).ends_with('\r\n\r\nbbbb')
	// another inode, with the old size and mtime
	tmp := os.join_path(dir, 'a.tmp')
	write_cache_file(tmp, 'cccc', updated)
	os.mv(tmp, p) or { panic(err) }
	assert static_get(mut c, dir, plain).ends_with('\r\n\r\ncccc')
	// a .br copy, served from the cache and replaced like the file
	write_cache_file(br, 'BR-1', initial)
	settle()
	assert static_get(mut c, dir, compressed).ends_with('\r\n\r\nBR-1')
	assert static_get(mut c, dir, compressed).ends_with('\r\n\r\nBR-1')
	write_cache_file(br, 'BR-2', updated)
	assert static_get(mut c, dir, compressed).ends_with('\r\n\r\nBR-2')
	os.rm(br) or { panic(err) }
	assert static_get(mut c, dir, compressed).ends_with('\r\n\r\ncccc')
	os.rm(p) or { panic(err) }
	assert static_get(mut c, dir, plain).starts_with('HTTP/1.1 404 ')
}

// Over HTTP/2 and HTTP/3 a cached body stays in the cache for the engine to frame
// (file_mem, out holds the head), and follows the disk the same way.
fn test_cached_body_is_left_for_h2_and_h3() {
	dir := cache_dir('mem')
	defer {
		os.rmdir_all(dir) or {}
	}
	p := os.join_path(dir, 'a.txt')
	os.write_file(p, 'aaaa') or { panic(err) }
	settle()
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: 4096}
	c.proto = 2
	r := static_get(mut c, dir, cache_request('a.txt', ''))
	$if windows {
		assert r.ends_with('\r\n\r\naaaa') // nothing is cached
		return
	}
	assert r.ends_with('\r\n\r\n') && unsafe { tos(c.file_mem, int(c.file_left)) } == 'aaaa'
	assert static_get(mut c, dir, cache_request('a.txt', 'Range: bytes=1-2\r\n')).ends_with('\r\n\r\n')
	assert unsafe { tos(c.file_mem, int(c.file_left)) } == 'aa'
	os.write_file(p, 'bbbb') or { panic(err) }
	settle()
	assert static_get(mut c, dir, cache_request('a.txt', '')).ends_with('\r\n\r\n')
	assert unsafe { tos(c.file_mem, int(c.file_left)) } == 'bbbb'
	c.proto = 0
	assert static_get(mut c, dir, cache_request('a.txt', '')).ends_with('\r\n\r\nbbbb') && isnil(c.file_mem)
}

// share_stats: what stat said, also that there is no such file, holds for the rest of the
// turn, for a request over HTTP/2 with no middleware and for nobody else.
fn test_stats_are_shared_within_a_turn() {
	dir := cache_dir('turn')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut c := Ctx.new()
	c.out = []u8{cap: 4096}
	one := [Handler(fn (mut c Ctx) {})]
	status := fn [dir] (mut c Ctx, proto u8, chain []Handler) int {
		again(mut c, cache_request('a.txt', ''))
		c.proto = proto
		c.chain = chain
		c.share_stats()
		c.static_file(dir, 'a.txt', precompressed: true)
		c.stat_share = false
		return c.status
	}
	assert status(mut c, 2, one) == 404
	os.write_file(os.join_path(dir, 'a.txt'), 'a') or { panic(err) }
	assert status(mut c, 2, one) == 404
	assert status(mut c, 0, one) == 200
	assert status(mut c, 3, one) == 200
	two := [one[0], one[0]]
	assert status(mut c, 2, two) == 200
	c.stat_turn++
	assert status(mut c, 2, one) == 200
	os.rm(os.join_path(dir, 'a.txt')) or { panic(err) }
	c.stat_turn++
	assert status(mut c, 2, one) == 404
	assert c.stats.len == stat_slots
}

const budget_file_count = file_cache_max / file_inline_max + 3

// Past file_cache_max, files are still served, from disk.
fn test_cache_stays_within_its_budget() {
	dir := cache_dir('budget')
	defer {
		os.rmdir_all(dir) or {}
	}
	requests := [budget_file_count]CacheRequest{init: cache_request('${index}.bin', '')}
	contents := [10]string{init: strings.repeat(u8(`0` + index), file_inline_max)}
	suffixes := [10]string{init: '${index}'.repeat(64)}
	for i, req in requests {
		os.write_file(os.join_path(dir, req.rel), contents[i % 10]) or { panic(err) }
	}
	settle()
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: file_inline_max + 4096}
	for _ in 0 .. 2 {
		for i, req in requests {
			r := static_get(mut c, dir, req)
			assert r.starts_with('HTTP/1.1 200 ') && r.ends_with(suffixes[i % 10]), '${i}'
		}
	}
	assert c.fcache_bytes <= file_cache_max
	$if !windows {
		assert c.fcache.len == file_cache_max / file_inline_max
	}
}

// Files past file_inline_max are kept for HTTP/2 only, and leave half of the budget to
// the small ones.
fn test_large_files_are_kept_for_h2() {
	dir := cache_dir('large')
	defer {
		os.rmdir_all(dir) or {}
	}
	n := file_cache_max / file_cache_big
	for i in 0 .. n {
		os.write_file(os.join_path(dir, '${i}.bin'), '${i % 10}'.repeat(file_cache_big)) or {
			panic(err)
		}
	}
	os.write_file(os.join_path(dir, 'over.bin'), 'x'.repeat(file_cache_big + 1)) or { panic(err) }
	os.write_file(os.join_path(dir, 'small.txt'), 'small') or { panic(err) }
	settle()
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: 4096}
	c.proto = 2
	for name in ['over.bin', '0.bin', '0.bin', 'small.txt'] {
		static_get(mut c, dir, cache_request(name, ''))
		$if !windows {
			assert isnil(c.file_mem) == (name == 'over.bin'), name
			assert (c.file_fd >= 0) == (name == 'over.bin'), name
		}
		close_fd(c.file_fd)
	}
	// HTTP/1.1 has sendfile: it opens the file although there is a copy
	c.proto = 0
	static_get(mut c, dir, cache_request('0.bin', ''))
	assert c.file_fd >= 0 && c.file_left == file_cache_big && isnil(c.file_mem)
	close_fd(c.file_fd)
	c.proto = 2
	for i in 0 .. n {
		static_get(mut c, dir, cache_request('${i}.bin', ''))
		assert c.file_left == file_cache_big
		close_fd(c.file_fd)
	}
	assert c.fcache_bytes <= file_cache_max / 2
}

struct RangeCase {
	header string
	start  i64
	end    i64
}

const range_cases = [
	RangeCase{'bytes=0-0', 0, 0},
	RangeCase{'bytes=0-99', 0, 99},
	RangeCase{'bytes=10-', 10, 99},
	RangeCase{'bytes=90-500', 90, 99},
	RangeCase{'bytes=-10', 90, 99},
	RangeCase{'bytes=-1000', 0, 99},
	RangeCase{'Bytes=1-2', 1, 2},
	RangeCase{' bytes=1-2 ', 1, 2},
	RangeCase{'bytes=100-', range_unsatisfiable, range_unsatisfiable},
	RangeCase{'bytes=-0', range_unsatisfiable, range_ignore},
	RangeCase{'bytes=5-4', range_ignore, range_ignore},
	RangeCase{'bytes=1-2,4-5', range_ignore, range_ignore},
	RangeCase{'bytes=-', range_ignore, range_ignore},
	RangeCase{'bytes=a-b', range_ignore, range_ignore},
	RangeCase{'bytes 1-2', range_ignore, range_ignore},
	RangeCase{'lines=1-2', range_ignore, range_ignore},
	RangeCase{'bytes=1 -2', range_ignore, range_ignore},
	RangeCase{'bytes=99999999999999999999999-', range_unsatisfiable, range_unsatisfiable},
]!

fn test_parse_range() {
	for tc in range_cases {
		start, end := parse_range(tc.header, 100)
		if tc.start == range_unsatisfiable || tc.start == range_ignore {
			assert start == tc.start, tc.header
		} else {
			assert start == tc.start && end == tc.end, tc.header
		}
	}
}

const test_matching_etag_lists = ['"5f-1a"', 'W/"5f-1a"', '"x", "5f-1a"', '"x",W/"5f-1a"', '*',
	' "5f-1a" ']!
const test_nonmatching_etag_lists = ['"5f-1b"', '5f-1a', '', '"5f-1a', 'W/', '"5f-1a"x']!

fn test_etag_lists() {
	e := '"5f-1a"'
	for list in test_matching_etag_lists {
		assert etag_listed(list, e), list
	}
	for list in test_nonmatching_etag_lists {
		assert !etag_listed(list, e), list
	}
}

fn test_content_types() {
	assert content_type_for('a/b/index.HTML') == 'text/html; charset=utf-8'
	assert content_type_for('x.min.js') == 'text/javascript; charset=utf-8'
	assert content_type_for('font.woff2') == 'font/woff2'
	assert content_type_for('dir.d/README') == 'application/octet-stream'
	assert content_type_for('noext') == 'application/octet-stream'
	assert content_type_for('trailing.') == 'application/octet-stream'
}

fn rel_path(rel string, dotfiles bool) ?string {
	mut c := Ctx.new()
	append_str(mut c.pbuf, 'root/')
	if !c.append_rel(rel, dotfiles) {
		return none
	}
	return c.pbuf.bytestr()
}

const test_invalid_relative_paths = ['..', 'a/../b', '%2e%2e', 'a/%2E%2E/b', '.', 'a/./b', '..%2fx',
	'a%00b', 'a%5cb', 'a\\b', '%', '%2', '%g0', '.env', 'a/.git/config']!

fn test_relative_paths() {
	assert rel_path('a/b.txt', false) or { '' } == 'root/a/b.txt'
	assert rel_path('', false) or { '' } == 'root/'
	assert rel_path('a//b/', false) or { '' } == 'root/a/b'
	assert rel_path('a%20b', false) or { '' } == 'root/a b'
	assert rel_path('a%2Fb', false) or { '' } == 'root/a/b'
	assert rel_path('.well-known/x', true) or { '' } == 'root/.well-known/x'
	for bad in test_invalid_relative_paths {
		assert rel_path(bad, false) == none, bad
	}
	assert rel_path('..', true) == none && rel_path('.', true) == none
}

// rand_bytes is a fixed pseudo-random sequence over the first k byte values.
fn rand_bytes(n int, k int, seed u32) []u8 {
	mut out := []u8{len: n}
	fill_rand_bytes(mut out, n, k, seed)
	return out
}

fn fill_rand_bytes(mut out []u8, n int, k int, seed u32) {
	mut x := seed
	// Most fixture alphabets are powers of two. Keep the modulo path for the rest.
	mask := u32(k - 1)
	if u32(k) & mask == 0 {
		for mut byte in out[..n] {
			x = x * 1664525 + 1013904223
			byte = u8((x >> 16) & mask)
		}
		return
	}
	for mut byte in out[..n] {
		x = x * 1664525 + 1013904223
		byte = u8((x >> 16) % u32(k))
	}
}

fn round_trip(mut d Deflater, src []u8, label string) int {
	packed := d.gzip(src) or { panic(err) }
	assert packed.len <= 10 + src.len + 5 * (src.len / max_chunk + 1) + 8, label
	back := vgzip.decompress(packed) or { panic('${label}: ${err}') }
	assert back == src, label
	return packed.len
}

// match_len against a byte-by-byte count: a difference at every offset across the
// 8-byte words, and none up to the limit.
fn test_match_len() {
	base := rand_bytes(64, 256, 9)
	mut other := base.clone()
	for diff in 4 .. 41 {
		other[diff] ^= 0x5a
		for lim in [diff, diff + 1, 40, 41, 64]! {
			mut want := 4
			for want < lim && base[want] == other[want] {
				want++
			}
			assert match_len(&u8(base.data), &u8(other.data), lim) == want, 'diff ${diff} lim ${lim}'
		}
		other[diff] = base[diff]
	}
	same := rand_bytes(300, 256, 3)
	assert match_len(&u8(same.data), &u8(same.data), 258) == 258
}

const longest_test_run = 70000
const test_deflate_lengths = [3, 4, 5, 257, 258, 259, 260, 1000, longest_test_run]!

fn test_round_trips_edge_shapes() {
	mut d := new_deflater()
	round_trip(mut d, []u8{}, 'empty')
	round_trip(mut d, [u8(7)], 'one byte')
	run := request_bytes('a'.repeat(longest_test_run))
	for n in test_deflate_lengths {
		round_trip(mut d, view(run, 0, n), 'run ${n}')
	}
	round_trip(mut d, request_bytes('abcabcabcabcabcabcabcabcabcabcabcabcabcabcabc'), 'period 3')
	round_trip(mut d, request_bytes('{"a":1}'.repeat(5000)), 'json repeat')
}

fn test_round_trips_across_chunks() {
	mut d := new_deflater()
	mut src := []u8{len: 200000}
	for n in [max_chunk - 1, max_chunk, max_chunk + 1, 2 * max_chunk + 7, src.len]! {
		fill_rand_bytes(mut src, n, 256, u32(n))
		mut block := view(src, 0, n)
		round_trip(mut d, block, 'random ${n}')
		// The same seed modulo four gives the low two bits of each byte.
		for mut byte in block {
			byte &= 3
		}
		round_trip(mut d, block, 'alphabet 4, ${n}')
	}
}

fn test_round_trips_mixed() {
	mut d := new_deflater()
	alphabets := [2, 3, 16, 64, 256]!
	mut src := []u8{len: 20000}
	for seed in 0 .. 200 {
		n := int((u32(seed) * 2654435761) % u32(src.len))
		k := alphabets[seed % alphabets.len]
		fill_rand_bytes(mut src, n, k, u32(seed))
		round_trip(mut d, view(src, 0, n), 'seed ${seed}')
	}
}

fn test_round_trips_json_pages() {
	mut d := new_deflater()
	mut page := strings.new_builder(50 * 200)
	page.write_string('{"items":[')
	for i in 0 .. 50 {
		if i > 0 {
			page.write_u8(`,`)
		}
		page.write_string('{"id":${i},"name":"Item ${i * 7 % 13}","category":"tools","price":${i * 31 % 500},"quantity":${i % 9},"active":${i % 2 == 0},"tags":["sale","new"],"rating":{"score":${i % 50},"count":${i * 3}},"total":${i * 977}}')
	}
	page.write_string('],"count":50}')
	// The finished builder transfers its buffer to src and is never used again.
	src := unsafe { page.reuse_as_plain_u8_array() }
	packed_len := round_trip(mut d, src, 'json page')
	assert packed_len * 4 < src.len // compresses like JSON should
}

fn test_crc32() {
	assert crc32(c'123456789', 9) == 0xcbf43926
	src := rand_bytes(1001, 256, 9)
	mut bitwise := u32(0xffffffff)
	for b in src {
		bitwise ^= b
		for _ in 0 .. 8 {
			bitwise = if bitwise & 1 != 0 { (bitwise >> 1) ^ 0xedb88320 } else { bitwise >> 1 }
		}
	}
	assert crc32(src.data, src.len) == ~bitwise
}

fn test_symbol_tables_cover_every_length_and_distance() {
	for dist in 1 .. window_size + 1 {
		s := dist_sym(dist)
		base := int(dist_base[s])
		assert dist >= base && dist < base + (1 << int(dist_xbits[s])), 'distance ${dist}'
	}
	for l in 3 .. max_match + 1 {
		s := len_sym[l]
		base := int(len_base[s])
		assert l >= base && l < base + (1 << int(len_xbits[s])), 'length ${l}'
	}
}

const test_crc_offsets = [0, 1, 7, 15]!

// crc32 takes the carry-less multiplication path for 64 bytes and up where the CPU
// has it; every length and alignment around the block sizes must agree with the
// plain table method.
fn test_crc32_matches_the_table_method_at_every_length() {
	lengths := 1100
	src := rand_bytes(lengths + test_crc_offsets.last(), 256, 77)
	for off in test_crc_offsets {
		suffix := view(src, off, lengths)
		// Extend the reference CRC by one byte for each successive prefix.
		mut c := u32(0xffffffff)
		for n in 0 .. lengths {
			if n > 0 {
				c = crc_table[(c ^ suffix[n - 1]) & 0xff] ^ (c >> 8)
			}
			assert crc32(suffix.data, n) == ~c, 'offset ${off} length ${n}'
		}
	}
	println('clmul path: ${have_clmul}')
}

struct Msg {
	message string
}

fn serve_once(mut c Ctx, raw []u8, f Frame, n int) {
	unsafe {
		c.out.len = 0
	}
	parse_head(raw, f.head_end, mut c.head) or { panic(err) }
	c.begin(view(raw, 0, n))
	c.set_body(view(raw, f.head_end, f.content_length))
	c.chain[0](mut c)
}

const big_msg = 'x'.repeat(600)

fn big_json(mut c Ctx) {
	c.json(200, Msg{ message: big_msg })
}

fn small_text(mut c Ctx) {
	c.text(200, 'small')
}

fn gz_run(raw string, h Handler) !Ctx {
	mut c := test_ctx(raw)!
	c.deflater = new_deflater()
	c.chain = [Handler(gzip_middleware), h]
	c.chain[0](mut c)
	return c
}

fn test_gzip_round_trips() {
	mut d := new_deflater()
	for src in ['', 'hello', '{"a":1}'.repeat(5000)] {
		packed := d.gzip(request_bytes(src))!
		back := vgzip.decompress(packed)!
		assert str_view(back, 0, back.len) == src
	}
}

fn test_accepts_gzip() {
	yes := ['gzip', 'gzip, br', 'br;q=1, gzip;q=0.8', 'GZIP', '*', 'identity, *;q=0.5', 'gzip;q=1.0']!
	no := ['', 'br', 'gzip;q=0', 'gzip; q=0.000, *', '*;q=0.5, gzip;q=0', '*;q=0', 'gzipx', 'x-gzip',
		'gzip;q=0\t, br']!
	for v in yes {
		assert accepts_gzip(v), v
	}
	for v in no {
		assert !accepts_gzip(v), v
	}
}

const test_compressible_types = ['text/plain; charset=utf-8', 'application/json',
	'application/javascript', 'image/svg+xml', 'application/xml', 'Text/HTML']!
const test_uncompressed_types = ['image/png', 'application/octet-stream', '']!

fn test_compressible() {
	for t in test_compressible_types {
		assert compressible(t), t
	}
	for t in test_uncompressed_types {
		assert !compressible(t), t
	}
}

fn test_middleware_compresses_when_accepted() {
	c := gz_run('GET / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip, br\r\n\r\n', big_json)!
	s := str_view(c.out, 0, c.out.len)
	assert s.contains('Content-Encoding: gzip\r\n')
	assert s.contains('Vary: Accept-Encoding\r\n')
	body_start := s.index('\r\n\r\n')? + 4
	body := c.out[body_start..]
	assert s.contains('Content-Length: ${body.len}\r\n')
	back := vgzip.decompress(body)!
	assert str_view(back, 0, back.len) == '{"message":"${big_msg}"}'
}

fn test_middleware_passes_through() {
	plain := gz_run('GET / HTTP/1.1\r\nHost: h\r\n\r\n', big_json)!
	ps := str_view(plain.out, 0, plain.out.len)
	assert !ps.contains('Content-Encoding') && ps.contains('Vary: Accept-Encoding\r\n')
	assert ps.ends_with('{"message":"${big_msg}"}')
	small := gz_run('GET / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip\r\n\r\n', small_text)!
	ss := str_view(small.out, 0, small.out.len)
	assert !ss.contains('Content-Encoding') && !ss.contains('Vary') && ss.ends_with('small')
	head := gz_run('HEAD / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip\r\n\r\n', big_json)!
	assert str_view(head.out, 0, head.out.len).ends_with('\r\n\r\n')
}

fn test_middleware_allocates_nothing() {
	raw := request_bytes('GET /j HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip, br\r\n\r\n')
	mut f := Frame{}
	n := frame(raw, mut f, Limits{})!
	mut c := Ctx.new()
	c.out = []u8{cap: 8192}
	c.deflater = new_deflater()
	c.chain = [Handler(gzip_middleware), Handler(big_json)]
	for _ in 0 .. 100 {
		serve_once(mut c, raw, f, n)
	}
	before := allocated_bytes()
	for _ in 0 .. 5000 {
		serve_once(mut c, raw, f, n)
	}
	assert allocated_bytes() - before == 0
}

const test_append_int_values = [i64(0), 7, -7, 10, 99, 100, 1234567890, -9223372036854775807 - 1,
	9223372036854775807]!

fn test_append_int_matches_str() {
	mut out := []u8{cap: 64}
	for n in test_append_int_values {
		unsafe {
			out.len = 0
		}
		append_int(mut out, n)
		assert str_view(out, 0, out.len) == n.str()
	}
}

fn test_put_spare_full_and_slice() {
	mut out := []u8{cap: 8}
	put(mut out, c'abc', 3) // spare capacity
	put(mut out, c'defghij', 7) // past cap: grows
	put(mut out, c'x', 0)
	assert str_view(out, 0, out.len) == 'abcdefghij'
	// a slice shares its parent's block: appending must not write into the parent
	mut parent := 'abcdef'.bytes()
	parent << `g` // leave spare capacity behind the slice
	mut s := unsafe { parent[..2] } // a real slice: a plain `mut s := parent[..2]` is a clone
	unsafe {
		s.cap = 4 // V gives slices cap == len; spare room would make put write into parent
	}
	put(mut s, c'XY', 2)
	assert str_view(s, 0, s.len) == 'abXY'
	assert str_view(parent, 0, parent.len) == 'abcdefg'
}

fn test_views_share_memory() {
	buf := request_bytes('GET /abc HTTP/1.1')
	v := view(buf, 4, 4)
	assert str_view(v, 0, v.len) == '/abc'
	assert unsafe { &u8(v.data) } == unsafe { &u8(buf.data) + 4 }
	s := str_view(buf, 4, 4)
	assert s == '/abc'
	assert s.str == unsafe { &u8(buf.data) + 4 }
	assert str_view(buf, 0, 0) == ''
}

fn test_case_and_tokens() {
	assert eq_ci('Content-Length', 'content-length')
	assert !eq_ci('Content-Lengt', 'content-length')
	assert lower(`A`) == `a` && lower(`z`) == `z` && lower(`-`) == `-`
	for c in "!#$%&'*+-.^_`|~09azAZ" {
		assert is_tchar(c)
	}
	for c in ' \t"(),/:;<=>?@[\\]{}\x7f\x00' {
		assert !is_tchar(c)
	}
}

const test_invalid_integers = ['', ' ', '-', '1x', '0x10', '1234567890123456789']!

fn test_parse_i64() {
	assert parse_i64('42')? == 42
	assert parse_i64(' -17 ')? == -17
	assert parse_i64('+5')? == 5
	assert parse_i64('20\r\n')? == 20
	for bad in test_invalid_integers {
		if _ := parse_i64(bad) {
			assert false, bad
		}
	}
}

fn test_helpers_allocate_nothing() {
	buf := request_bytes('GET /abc HTTP/1.1')
	mut out := []u8{cap: 4096}
	before := allocated_bytes()
	for i in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		append_str(mut out, str_view(buf, 0, 3))
		append_bytes(mut out, view(buf, 4, 4))
		append_int(mut out, i64(i))
		_ = eq_ci(str_view(buf, 9, 8), 'http/1.1')
		_ = parse_i64(str_view(buf, 5, 3)) or { 0 }
	}
	assert allocated_bytes() - before == 0
}

fn post(content_type string, body string) !Ctx {
	return test_ctx('POST /f HTTP/1.1\r\nHost: h\r\nContent-Type: ${content_type}\r\nContent-Length: ${body.len}\r\n\r\n${body}')!
}

const mp_body = 'preamble\r\n--XyZ\r\nContent-Disposition: form-data; name="title"\r\n\r\nHello, world\r\n--XyZ\r\nContent-Disposition: form-data; name="doc"; filename="C:\\docs\\a;b.txt"\r\nContent-Type: text/plain\r\n\r\nline 1\r\nline 2 --XyZ not a delimiter\r\n\r\n--XyZ\r\ncontent-disposition: FORM-DATA; filename=""; name=empty\r\n\r\n\r\n--XyZ\r\nContent-Disposition: form-data; name="n"\r\n\r\n42\r\n--XyZ--\r\nepilogue'

fn test_urlencoded_values_are_decoded() {
	mut c := post('application/x-www-form-urlencoded; charset=UTF-8',
		'a=1&name=Ada+Lovelace&e%3D=%C3%A9&flag&n=-7')!
	assert c.form_value('name')? == 'Ada Lovelace'
	assert c.form_value('e=')? == 'é'
	assert c.form_value('flag')? == ''
	assert c.form_int('n')? == -7
	assert c.form_value('a')? == '1'
	if _ := c.form_value('missing') {
		assert false
	}
	if _ := c.form_file('a') {
		assert false
	}
	// the query is not the form
	mut q :=
		test_ctx('POST /f?x=1 HTTP/1.1\r\nHost: h\r\nContent-Type: application/x-www-form-urlencoded\r\nContent-Length: 3\r\n\r\ny=2')!
	assert q.form_value('y')? == '2'
	if _ := q.form_value('x') {
		assert false
	}
}

fn test_chunked_form_body() {
	mut c :=
		test_ctx('POST /f HTTP/1.1\r\nHost: h\r\nContent-Type: application/x-www-form-urlencoded\r\nTransfer-Encoding: chunked\r\n\r\n4\r\na=1&\r\n5\r\nb=%41\r\n0\r\n\r\n')!
	assert c.form_value('b')? == 'A'
	assert c.form_value('a')? == '1'
}

const test_non_form_types = ['text/plain', 'application/x-www-form-urlencodedX', 'application/json']!

fn test_form_needs_a_form_content_type() {
	for ct in test_non_form_types {
		mut c := post(ct, 'a=1')!
		if _ := c.form_value('a') {
			assert false, ct
		}
	}
	mut c := test_ctx('POST /f HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\na=1')!
	if _ := c.form_value('a') {
		assert false
	}
	mut it := c.form_parts()
	if _ := it.next() {
		assert false
	}
	assert !it.malformed()
}

const multipart_names = ['title', 'doc', 'empty', 'n']

fn test_multipart_parts() {
	mut c := post('multipart/form-data; boundary=XyZ', mp_body)!
	assert c.form_value('title')? == 'Hello, world'
	assert c.form_int('n')? == 42
	if _ := c.form_value('doc') {
		assert false // a file is not a value
	}
	f := c.form_file('doc')?
	assert f.is_file()
	assert f.filename == 'C:\\docs\\a;b.txt'
	assert f.safe_filename()? == 'a;b.txt'
	assert f.content_type == 'text/plain'
	assert str_view(f.data, 0, f.data.len) == 'line 1\r\nline 2 --XyZ not a delimiter\r\n'
	e := c.form_file('empty')?
	assert e.filename == '' && e.data.len == 0
	if _ := e.safe_filename() {
		assert false
	}
	mut names := []string{cap: multipart_names.len}
	mut it := c.form_parts()
	for {
		p := it.next() or { break }
		names << p.name
	}
	assert names == multipart_names
	assert !it.malformed()
}

fn test_multipart_boundary_forms() {
	// quoted boundary, no preamble, transport padding after a delimiter
	body := '--a b\r\nContent-Disposition: form-data; name=x\r\n\r\n1\r\n--a b  \r\nContent-Disposition: form-data; name="y"\r\n\r\n2\r\n--a b--'
	mut c := post('Multipart/Form-Data; charset=utf-8; boundary="a b"', body)!
	assert c.form_value('x')? == '1'
	assert c.form_value('y')? == '2'
	// a part with no headers, and one that is not form-data, are walked past
	body2 := '--b\r\n\r\nraw\r\n--b\r\nContent-Disposition: attachment; name="z"\r\n\r\nno\r\n--b\r\nContent-Disposition: form-data; name="z"\r\n\r\nyes\r\n--b--\r\n'
	mut d := post('multipart/form-data; boundary=b', body2)!
	assert d.form_value('z')? == 'yes'
	mut it := d.form_parts()
	data := it.next()?.data
	assert str_view(data, 0, data.len) == 'yes'
}

struct MultipartCase {
	name         string
	content_type string
	body         string
}

const malformed_parts = [
	MultipartCase{'no boundary', 'multipart/form-data', '--b\r\n\r\nx\r\n--b--'},
	MultipartCase{'empty boundary', 'multipart/form-data; boundary=""', '--\r\n\r\nx\r\n----'},
	MultipartCase{'no delimiter', 'multipart/form-data; boundary=b', 'just text'},
	MultipartCase{'unterminated part', 'multipart/form-data; boundary=b', '--b\r\nContent-Disposition: form-data; name="a"\r\n\r\nvalue'},
	MultipartCase{'unended headers', 'multipart/form-data; boundary=b', '--b\r\nContent-Disposition: form-data; name="a"'},
	MultipartCase{'junk after delim', 'multipart/form-data; boundary=b', '--bjunk\r\n\r\nx\r\n--b--'},
	MultipartCase{'boundary with @', 'multipart/form-data; boundary=a@b', '--a@b\r\nContent-Disposition: form-data; name="a"\r\n\r\nx\r\n--a@b--'},
	MultipartCase{'ends in a space', 'multipart/form-data; boundary="b "', '--b \r\nContent-Disposition: form-data; name="a"\r\n\r\nx\r\n--b --'},
]!

fn test_malformed_multipart_stops() {
	for tc in malformed_parts {
		mut c := post(tc.content_type, tc.body)!
		mut it := c.form_parts()
		if _ := it.next() {
			assert false, tc.name
		}
		assert it.malformed(), tc.name
		if _ := c.form_value('a') {
			assert false, tc.name
		}
	}
	// the parts before the damage are still returned
	mut c := post('multipart/form-data; boundary=b',
		'--b\r\nContent-Disposition: form-data; name="a"\r\n\r\n1\r\n--b\r\nContent-Disposition: form-data; name="b"\r\n\r\n2')!
	mut it := c.form_parts()
	assert it.next()?.name == 'a'
	if _ := it.next() {
		assert false
	}
	assert it.malformed()
}

fn test_param_parsing() {
	v := 'form-data; filename="x.txt"; name="file"'
	s := param_span(v, 'name')
	assert sub_view(v, s.start, s.len) == 'file' // not the tail of filename
	assert !param_span("form-data; filename*=UTF-8''x", 'filename').found()
	assert media_param('multipart/form-data; BOUNDARY = "q;r" ; x=1', 'boundary') == 'q;r'
	assert media_param('multipart/form-data;boundary=abc', 'boundary') == 'abc'
	assert media_param('multipart/form-data', 'boundary') == ''
	assert is_media('form-data', 'form-data')
	assert is_media('form-data ;name=a', 'form-data')
	assert !is_media('form-database', 'form-data')
}

struct FilenameCase {
	raw  string
	want string
}

const filename_cases = [
	FilenameCase{'a.txt', 'a.txt'},
	FilenameCase{'dir/sub/a.txt', 'a.txt'},
	FilenameCase{'..\\..\\x.exe', 'x.exe'},
	FilenameCase{'/etc/passwd', 'passwd'},
	FilenameCase{'..', ''},
	FilenameCase{'a/.', ''},
	FilenameCase{'a/', ''},
	FilenameCase{'', ''},
	FilenameCase{'a\x00b', ''},
]!

fn test_safe_filename() {
	for tc in filename_cases {
		p := FormPart{
			filename: tc.raw
		}
		got := p.safe_filename() or { '' }
		assert got == tc.want, tc.raw
	}
}

// A form is read in place: once the buffers are grown, nothing is allocated.
fn test_forms_allocate_nothing() {
	mut u := post('application/x-www-form-urlencoded', 'a=1&name=Ada+Lovelace&n=7')!
	mut m := post('multipart/form-data; boundary=XyZ', mp_body)!
	for _ in 0 .. 100 {
		run_forms(mut u, mut m)
	}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		run_forms(mut u, mut m)
	}
	assert allocated_bytes() - before == 0
}

fn run_forms(mut u Ctx, mut m Ctx) {
	unsafe {
		u.qbuf.len = 0
	}
	assert (u.form_value('name') or { '' }).len == 12
	assert (u.form_int('n') or { 0 }) == 7
	assert (m.form_value('title') or { '' }).len == 12
	f := m.form_file('doc') or { FormPart{} }
	assert (f.safe_filename() or { '' }) == 'a;b.txt'
	mut it := m.form_parts()
	mut n := 0
	for {
		if _ := it.next() {
			n++
		} else {
			break
		}
	}
	assert n == 4
}

fn parse_msg(raw string) !Head {
	return parse_request_bytes(request_bytes(raw))
}

fn parse_request_bytes(buf []u8) !Head {
	mut f := Frame{}
	frame(buf, mut f, Limits{})!
	if f.head_end <= 0 {
		return error_with_code('incomplete', -1)
	}
	mut h := Head{}
	parse_head(buf, f.head_end, mut h)!
	return h
}

fn span_str(raw string, s Span) string {
	if s.start < 0 || s.len < 0 || s.start > raw.len - s.len {
		panic('invalid request span ${s} for ${raw.len} bytes')
	}
	return sub_view(raw, s.start, s.len)
}

fn test_request_line() {
	raw := 'GET /hi/there?x=1&y=2 HTTP/1.1\r\nHost: localhost\r\nUser-Agent: t\r\n\r\n'
	h := parse_msg(raw)!
	assert h.method == .get
	assert span_str(raw, h.path) == '/hi/there'
	assert span_str(raw, h.query) == 'x=1&y=2'
	assert h.minor == 1
	assert h.nfields == 2
	assert span_str(raw, h.fields[1].name) == 'User-Agent'
	assert span_str(raw, h.fields[1].value) == 't'
	assert h.host_seen && h.keep_alive
}

fn test_targets() {
	abs := 'GET http://example.com/a/b?q=1 HTTP/1.1\r\nHost: x\r\n\r\n'
	h := parse_msg(abs)!
	assert span_str(abs, h.path) == '/a/b'
	assert span_str(abs, h.query) == 'q=1'
	bare := 'GET HTTPS://example.com HTTP/1.1\r\nHost: x\r\n\r\n'
	hb := parse_msg(bare)!
	assert hb.path.len == 0 && hb.query.len == 0
	star := 'OPTIONS * HTTP/1.1\r\nHost: x\r\n\r\n'
	hs := parse_msg(star)!
	assert hs.method == .options && span_str(star, hs.path) == '*'
	assert parse_msg('GET /x HTTP/1.1\r\nHost: x\r\n\r\n')!.query.len == 0
	assert method_of('PATCH') == .patch && method_of('get') == .other
		&& method_of('PURGE') == .other
}

fn test_keep_alive_rules() {
	assert parse_msg('GET / HTTP/1.1\r\nHost: x\r\n\r\n')!.keep_alive
	assert !parse_msg('GET / HTTP/1.1\r\nHost: x\r\nConnection: Close\r\n\r\n')!.keep_alive
	assert !parse_msg('GET / HTTP/1.0\r\n\r\n')!.keep_alive
	assert parse_msg('GET / HTTP/1.0\r\nConnection: Keep-Alive\r\n\r\n')!.keep_alive
	assert parse_msg('GET / HTTP/1.1\r\nHost: x\r\nConnection: keep-alive, Upgrade\r\n\r\n')!.keep_alive
	assert !parse_msg('GET / HTTP/1.1\r\nHost: x\r\nConnection: upgrade,close\r\n\r\n')!.keep_alive
}

fn test_unsupported_version_is_505() {
	parse_msg('GET / HTTP/2.0\r\n\r\n') or {
		assert err.code() == 505
		return
	}
	assert false, 'HTTP/2.0 accepted'
}

fn parse_status(raw string) int {
	parse_msg(raw) or { return err.code() }
	return 0
}

// What Http11Probe (HttpArena's compliance column) holds a server to.
fn test_malformed_request_lines_are_400() {
	for raw in [
		'GET / HTTP/1\r\nHost: x\r\n\r\n',
		'GET / HTTP/01.01\r\nHost: x\r\n\r\n',
		'GET / http/1.1\r\nHost: x\r\n\r\n',
		'GET / HTTP/1.1.1\r\nHost: x\r\n\r\n',
		'GET * HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET /caf\xc3\xa9 HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET /\xc0\xaf HTTP/1.1\r\nHost: x\r\n\r\n',
	]! {
		assert parse_status(raw) == 400, raw
	}
	assert parse_status('GET / HTTP/3.0\r\nHost: x\r\n\r\n') == 505
	assert parse_status('OPTIONS * HTTP/1.1\r\nHost: x\r\n\r\n') == 0
}

const host_header = 'GET / HTTP/1.1\r\nHost: '

fn test_host_values() {
	for raw in [
		host_header + '\r\n\r\n',
		host_header + 'user@x\r\n\r\n',
		host_header + 'x/path\r\n\r\n',
		host_header + 'a, b\r\n\r\n',
		host_header + 'a b\r\n\r\n',
		host_header + 'x?y\r\n\r\n',
		host_header + 'x#y\r\n\r\n',
	]! {
		assert parse_status(raw) == 400, raw
	}
	for raw in [
		host_header + 'localhost\r\n\r\n',
		host_header + 'localhost:8080\r\n\r\n',
		host_header + '127.0.0.1:1\r\n\r\n',
		host_header + '[::1]:8443\r\n\r\n',
		host_header + 'xn--d1a.example\r\n\r\n',
	]! {
		assert parse_status(raw) == 0, raw
	}
}

// numbered_request adds one X- header per index in first .. end after Host.
fn numbered_request(first int, end int) []u8 {
	mut raw := []u8{cap: 32 + (end - first) * 12}
	append_str(mut raw, 'GET / HTTP/1.1\r\nHost: x\r\n')
	for i in first .. end {
		append_str(mut raw, 'X-')
		append_int(mut raw, i)
		append_str(mut raw, ': v\r\n')
	}
	append_str(mut raw, '\r\n')
	return raw
}

fn test_too_many_fields_is_431() {
	parse_request_bytes(numbered_request(0, 32)) or {
		assert err.code() == 431
		return
	}
	assert false, '33 fields accepted'
}

fn test_exactly_max_fields_is_accepted() {
	h := parse_request_bytes(numbered_request(1, max_fields))!
	assert h.nfields == max_fields
}

// The positive control for every zero-allocation assert: allocated_bytes does see
// an allocation.
fn test_allocated_bytes_sees_an_allocation() {
	before := allocated_bytes()
	mut keep := [][]u8{}
	for _ in 0 .. 100 {
		keep << []u8{len: 1024}
	}
	$if gcboehm ?|| vgc ? {
		assert allocated_bytes() - before >= 100 * 1024
	} $else {
		// gc_heap_usage returns an empty report without a collector.
		assert allocated_bytes() == 0
	}
	assert keep.len == 100
}

fn test_parse_allocates_nothing() {
	buf := request_bytes('GET /baseline11?a=13&b=42 HTTP/1.1\r\nHost: localhost\r\nUser-Agent: wrk\r\nAccept: */*\r\nConnection: keep-alive\r\n\r\n')
	mut f := Frame{}
	n := frame(buf, mut f, Limits{})!
	assert n == buf.len
	mut h := Head{}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		parse_head(buf, f.head_end, mut h) or { panic(err) }
	}
	assert allocated_bytes() - before == 0
}

fn test_smuggling_cl_and_te_is_400() {
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\ncontent-length: 5\r\ntransfer-encoding: chunked\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\nTransfer-Encoding: chunked\r\n\r\n') == 400
}

const transfer_encoding_header = 'GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: '

fn test_te_value_must_be_chunked() {
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n') == 0
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: Chunked\r\n\r\n') == 0
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding:  chunked  \r\n\r\n') == 0
	for raw in [
		transfer_encoding_header + 'gzip\r\n\r\n',
		transfer_encoding_header + 'identity\r\n\r\n',
		transfer_encoding_header + 'foo\r\n\r\n',
		transfer_encoding_header + 'chunked, gzip\r\n\r\n',
		transfer_encoding_header + 'gzip, chunked\r\n\r\n',
		transfer_encoding_header + 'chunked chunked\r\n\r\n',
		transfer_encoding_header + '\r\n\r\n',
	]! {
		assert parse_status(raw) == 400, raw
	}
}

fn test_duplicate_framing_is_400() {
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nHost: y\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nHOST: y\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nContent-Length: 5\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\ncontent-length: 6\r\n\r\n') == 400
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n') == 400
}

const get_length_header = 'GET / HTTP/1.1\r\nHost: x\r\nContent-Length: '

fn test_cl_value_must_be_digits() {
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\n') == 0
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n') == 0
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length:  5\r\n\r\n') == 0
	assert parse_status('GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 5 \r\n\r\n') == 0
	for raw in [
		get_length_header + 'abc\r\n\r\n',
		get_length_header + '5, 5\r\n\r\n',
		get_length_header + '5 5\r\n\r\n',
		get_length_header + '+5\r\n\r\n',
		get_length_header + '-1\r\n\r\n',
		get_length_header + '5.0\r\n\r\n',
		get_length_header + '\r\n\r\n',
		get_length_header + '0x5\r\n\r\n',
		get_length_header + '5\r\nContent-Length: 6\r\n\r\n',
	]! {
		assert parse_status(raw) == 400, raw
	}
}

// frame_fast_n is frame_fast with the refusal in a slot: the same length, -1 or the
// same status and reason, and no allocation on success through either.
fn test_frame_fast_n_matches_frame_fast() {
	cases := [
		'GET / HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\n',
		'GET / HTTP/1.1',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\n\r\nab',
		chunked_req,
		'GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n',
		'GET  / HTTP/1.1\r\n\r\n',
		'GET / HTTP/2.0\r\n\r\n',
		'GET / HTTP/1.1\nHost: x\r\n\r\n',
		'GET / HTTP/1.1\r\n Host: x\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: a b\r\n\r\n',
		'POST / HTTP/1.1\r\nContent-Length: 99999999999\r\n\r\n',
		'POST / HTTP/1.1\r\nContent-Length: 2000000\r\n\r\n',
	]
	for raw in cases {
		b := request_bytes(raw)
		mut f1 := Frame{}
		mut h1 := Head{}
		mut want := 'n=0'
		if n := frame_fast(b, mut f1, mut h1, Limits{}) {
			want = 'n=${n}'
		} else {
			want = '${err.code()} ${err.msg()}'
		}
		mut f2 := Frame{}
		mut h2 := Head{}
		mut rej := HttpError{}
		n := frame_fast_n(b, mut f2, mut h2, Limits{}, mut rej)
		got := if n == -2 { '${rej.status} ${rej.reason}' } else { 'n=${n}' }
		assert got == want, raw
	}
	get := 'GET /plaintext HTTP/1.1\r\nHost: x\r\nAccept: */*\r\n\r\n'.bytes()
	mut rej := HttpError{}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		mut f := Frame{}
		mut h := Head{}
		_ = frame_fast_n(get, mut f, mut h, Limits{}, mut rej)
		f.reset()
		_ = frame_fast(get, mut f, mut h, Limits{}) or { -2 }
	}
	assert allocated_bytes() - before == 0
}

fn test_frame_fast_resumes_with_the_same_head() {
	buf := request_bytes('POST /save HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nok')
	mut f := Frame{}
	mut h := Head{}
	for i in 0 .. buf.len {
		assert frame_fast(view(buf, 0, i), mut f, mut h, Limits{})! == -1
	}
	assert f.head_end == buf.len - 2
	assert h.content_length == 2
	assert frame_fast(buf, mut f, mut h, Limits{})! == buf.len
	f.reset()
	assert f.head_end == 0
	assert parse_head_fast(buf, mut h)! == buf.len - 2
}

fn test_scan_words_keep_input_byte_order() {
	buf := request_bytes('x12345678')
	assert unsafe { load4(&buf[1]) } == 0x34333231
	assert unsafe { load8(&buf[1]) } == 0x3837363534333231
}

fn test_value_end_matches_bytewise_control_boundary() {
	mut buf := []u8{len: 32, init: `a`}
	for c in [u8(0x1f), 0x20, 0x7f, 0x80, 0x09]! {
		for offset in 0 .. 24 {
			buf[offset] = c
			expected := if c == 0x1f || c == 0x7f { offset } else { buf.len }
			assert value_end(buf, 0, buf.len) == expected
			buf[offset] = `a`
		}
	}
}

const chunked_req = 'POST /c HTTP/1.1\r\nHost: x\r\ntransfer-encoding: Chunked\r\n\r\n' +
	'4;name=val\r\nWiki\r\n5 ; a = "q\\"x"\r\npedia\r\nE\r\n in\r\n\r\nchunks.\r\n0\r\nX-Trailer: 1\r\n\r\n'

// request_bytes borrows a fixture for read-only checks.
fn request_bytes(s string) []u8 {
	// The fixture stays alive and unchanged for the lifetime of the view.
	return unsafe { s.str.vbytes(s.len) }
}

fn frame_all(raw string) !int {
	mut f := Frame{}
	return frame(request_bytes(raw), mut f, Limits{})
}

fn status_of(raw string) int {
	frame_all(raw) or { return err.code() }
	return 0
}

fn status_of_fast(raw string) int {
	mut f := Frame{}
	mut h := Head{}
	frame_fast(request_bytes(raw), mut f, mut h, Limits{}) or { return err.code() }
	return 0
}

fn test_content_length_framing() {
	get := 'GET / HTTP/1.1\r\nHost: x\r\n\r\n'
	assert frame_all(get + 'GET')! == get.len
	post := 'POST / HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello'
	assert frame_all(post + 'GET / HTTP/1.1')! == post.len
	assert frame_all('POST / HTTP/1.1\r\nContent-Length: 5\r\n\r\nhel')! == -1
	assert frame_all('GET / HTTP/1.1\r\nHost: x\r\n')! == -1
	lower_cl := 'POST / HTTP/1.1\r\ncontent-length:  2 \r\n\r\n20'
	assert frame_all(lower_cl)! == lower_cl.len
}

const post_length_header = 'POST / HTTP/1.1\r\nContent-Length: '

fn test_framing_errors_carry_status() {
	assert status_of('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\nhello') == 400
	assert status_of('POST / HTTP/1.1\r\nTransfer-Encoding: gzip\r\n\r\n') == 400
	assert status_of('POST / HTTP/1.1\r\nTransfer-Encoding: chunked, chunked\r\n\r\n0\r\n\r\n') == 400
	// a length past i64 is malformed, not too large
	for raw in [
		post_length_header + 'abc\r\n\r\nhello',
		post_length_header + '+5\r\n\r\nhello',
		post_length_header + '-1\r\n\r\nhello',
		post_length_header + '5, 5\r\n\r\nhello',
		post_length_header + '5 5\r\n\r\nhello',
		post_length_header + '\r\n\r\nhello',
		post_length_header + '99999999999999999999\r\n\r\nhello',
	]! {
		assert status_of(raw) == 400, raw
		assert status_of_fast(raw) == 400, raw
	}
	// lengths past the limit are too large rather than malformed
	for raw in [
		post_length_header + '2000000\r\n\r\n',
		post_length_header + '4294967301\r\n\r\n',
		post_length_header + '9223372036854775807\r\n\r\n',
	]! {
		assert status_of(raw) == 413, raw
		assert status_of_fast(raw) == 413, raw
	}
	lead := 'POST / HTTP/1.1\r\nContent-Length: 00000000002\r\n\r\n20'
	assert frame_all(lead)! == lead.len
	big := 'GET / HTTP/1.1\r\nX: ' + 'a'.repeat(70000) + '\r\n\r\n'
	assert status_of(sub_view(big, 0, big.len - 4)) == 431
	assert status_of(big) == 431
	// past the head limit before the request line ends: no method (400), a long target (414)
	assert status_of('G'.repeat(100000) + ' / HTTP/1.1\r\n\r\n') == 400
	assert status_of('GET /' + 'a'.repeat(100000)) == 414
}

const chunked_post_head = 'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n'

fn test_chunk_errors_carry_status() {
	// Reject prefixed, signed and overlong chunk sizes.
	for raw in [
		chunked_post_head + '0x5\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '-5\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '000000005\r\nhello\r\n0\r\n\r\n',
	]! {
		assert status_of(raw) == 400, raw
	}
	for raw in [
		chunked_post_head + '5\r\nhelloX0\r\n\r\n',
		chunked_post_head + '5\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5 x\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '0\r\nBad Trailer\r\n\r\n',
		chunked_post_head + '5 \r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;a=\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;a b\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;a@b\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;a="x\r\nhello\r\n0\r\n\r\n',
		chunked_post_head + '5;a;\r\nhello\r\n0\r\n\r\n',
	]! {
		assert status_of(raw) == 400, raw
	}
	oversize_body := chunked_post_head + 'ffffff\r\n'
	assert status_of(oversize_body) == 413
	oversize_trailer := chunked_post_head + '0\r\nX: ' + 'a'.repeat(9000) + '\r\n\r\n'
	assert status_of(oversize_trailer) == 431
	extension := chunked_post_head + '5;' + 'e'.repeat(5000)
	assert status_of(extension) == 400
	complete_extension := chunked_post_head + '5;' + 'e'.repeat(5000) + '\r\nhello\r\n0\r\n\r\n'
	assert status_of(complete_extension) == 400
}

// The body and trailer caps add up over chunks and trailer lines that are each under
// them, also when the message arrives one byte at a time.
fn test_chunk_caps_add_up_across_reads() {
	check_chunk_cap('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n8\r\n12345678\r\n8\r\n12345678\r\n0\r\n\r\n', 413)
	check_chunk_cap('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n' + 'X-T: aaaaaaaaaa\r\n'.repeat(600) + '\r\n', 431)
}

fn check_chunk_cap(msg string, want int) {
	small := Limits{
		max_body_bytes: 10
	}
	raw := request_bytes(msg)
	mut whole := Frame{}
	assert frame(raw, mut whole, small) or { err.code() } == want
	mut f := Frame{}
	mut got := 0
	for n in 1 .. raw.len + 1 {
		frame(view(raw, 0, n), mut f, small) or {
			got = err.code()
			break
		}
	}
	assert got == want
}

// A body of 1-byte chunks is too large once its framing passes 16 KiB and outweighs its
// data; small chunks with real data in them are not.
fn test_tiny_chunks_are_refused() {
	too_many_chunks := 'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n' + '1\r\na\r\n'.repeat(4000)
	assert status_of(too_many_chunks) == 413
	terminated := 'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n' + '1\r\na\r\n'.repeat(2000) + '0\r\n\r\n'
	assert frame_all(terminated)! > 0
	// 16-byte chunks: 6 bytes of framing each, under the data.
	// Append 30,000 chunks in batches without a second full-size body.
	batch := '10\r\nxxxxxxxxxxxxxxxx\r\n'.repeat(100)
	end := '0\r\n\r\n'
	mut msg := []u8{cap: chunked_post_head.len + batch.len * 300 + end.len}
	append_str(mut msg, chunked_post_head)
	for _ in 0 .. 300 {
		append_str(mut msg, batch)
	}
	append_str(mut msg, end)
	mut f := Frame{}
	assert frame(msg, mut f, Limits{ max_body_bytes: 1 << 20 })! == msg.len
}

fn test_expect_continue_is_flagged_once_head_is_complete() {
	mut f := Frame{}
	raw := request_bytes('POST / HTTP/1.1\r\nExpect: 100-Continue\r\nContent-Length: 2\r\n\r\n')
	assert frame(raw, mut f, Limits{})! == -1
	assert f.expect_continue
}

const fixed_length_req = 'POST /p HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello'
const next_req = 'GET /next HTTP/1.1\r\n\r\n'

// Feeding one byte at a time must end exactly at the message end, never earlier.
fn test_frame_resumes_byte_by_byte() {
	for pipeline in [chunked_req + next_req, fixed_length_req + next_req]! {
		msg_len := pipeline.len - next_req.len
		raw := request_bytes(pipeline)
		mut f := Frame{}
		mut done := false
		for n in 1 .. raw.len + 1 {
			got := frame(view(raw, 0, n), mut f, Limits{})!
			if got >= 0 {
				assert n == msg_len
				assert got == msg_len
				done = true
				break
			}
		}
		assert done
	}
}

fn test_decode_chunked() {
	raw := request_bytes(chunked_req)
	mut f := Frame{}
	assert frame(raw, mut f, Limits{})! == raw.len
	assert f.chunked
	mut out := []u8{cap: raw.len - f.head_end}
	decode_chunked(raw, f.head_end, mut out)
	assert str_view(out, 0, out.len) == 'Wikipedia in\r\n\r\nchunks.'
}

fn test_header_value_skips_request_line_and_trims() {
	head := request_bytes('GET /content-length: HTTP/1.1\r\nHost:  a.b \r\nX-Y:\r\n\r\n')
	h := header_value(head, 'host')
	assert str_view(head, h.start, h.len) == 'a.b'
	assert !header_value(head, 'content-length').found()
	e := header_value(head, 'x-y')
	assert e.found() && e.len == 0
}

fn test_framing_allocates_nothing() {
	get := request_bytes('GET /plaintext HTTP/1.1\r\nHost: x\r\nAccept: */*\r\n\r\n')
	post := request_bytes(chunked_req)
	mut out := []u8{cap: 256}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		mut f := Frame{}
		_ = frame(get, mut f, Limits{}) or { -2 }
		mut g := Frame{}
		_ = frame(post, mut g, Limits{}) or { -2 }
		unsafe {
			out.len = 0
		}
		decode_chunked(post, g.head_end, mut out)
	}
	assert allocated_bytes() - before == 0
}
