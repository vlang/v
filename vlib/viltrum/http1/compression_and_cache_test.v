module http1

import compress.gzip as vgzip
import os
import time

// again readies c, which keeps its file cache, for the next request raw.
fn again(mut c Ctx, raw string) {
	buf := raw.bytes()
	mut f := Frame{}
	n := frame(buf, mut f, Limits{}) or { panic(err) }
	unsafe {
		c.out.len = 0
	}
	parse_head(buf, f.head_end, mut c.head) or { panic(err) }
	c.begin(view(buf, 0, n))
}

fn static_get(mut c Ctx, dir string, rel string, extra string) string {
	again(mut c, 'GET /${rel} HTTP/1.1\r\nHost: x\r\n${extra}\r\n')
	c.static_file(dir, rel, precompressed: true)
	return c.out.bytestr()
}

fn cache_dir(name string) string {
	dir := os.join_path(os.temp_dir(), 'viltrum-fcache-${name}-${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// Cached copies follow the disk: a rewrite of the same size, a file replaced by
// another with the same size and mtime, a deleted file, a replaced .br copy.
fn test_cache_follows_the_disk() {
	dir := cache_dir('follow')
	defer {
		os.rmdir_all(dir) or {}
	}
	p := os.join_path(dir, 'a.txt')
	os.write_file(p, 'aaaa') or { panic(err) }
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: 4096}
	assert static_get(mut c, dir, 'a.txt', '').ends_with('\r\n\r\naaaa')
	assert static_get(mut c, dir, 'a.txt', '').ends_with('\r\n\r\naaaa')
	assert static_get(mut c, dir, 'a.txt', 'Range: bytes=1-2\r\n').ends_with('\r\n\r\naa')
	$if !windows {
		assert c.fcache.len == 1
	}
	time.sleep(20 * time.millisecond) // past the filesystem's timestamp granularity
	os.write_file(p, 'bbbb') or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', '').ends_with('\r\n\r\nbbbb')
	// another inode, with the old size and mtime
	attr := os.stat(p) or { panic(err) }
	tmp := os.join_path(dir, 'a.tmp')
	os.write_file(tmp, 'cccc') or { panic(err) }
	os.utime(tmp, int(attr.atime), int(attr.mtime)) or { panic(err) }
	os.mv(tmp, p) or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', '').ends_with('\r\n\r\ncccc')
	// a .br copy, served from the cache and replaced like the file
	os.write_file(p + '.br', 'BR-1') or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', 'Accept-Encoding: br\r\n').ends_with('\r\n\r\nBR-1')
	assert static_get(mut c, dir, 'a.txt', 'Accept-Encoding: br\r\n').ends_with('\r\n\r\nBR-1')
	time.sleep(20 * time.millisecond)
	os.write_file(p + '.br', 'BR-2') or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', 'Accept-Encoding: br\r\n').ends_with('\r\n\r\nBR-2')
	os.rm(p + '.br') or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', 'Accept-Encoding: br\r\n').ends_with('\r\n\r\ncccc')
	os.rm(p) or { panic(err) }
	assert static_get(mut c, dir, 'a.txt', '').starts_with('HTTP/1.1 404 ')
}

// Past file_cache_max, files are still served, from disk.
fn test_cache_stays_within_its_budget() {
	dir := cache_dir('budget')
	defer {
		os.rmdir_all(dir) or {}
	}
	n := file_cache_max / file_inline_max + 3
	for i in 0 .. n {
		os.write_file(os.join_path(dir, '${i}.bin'), '${i % 10}'.repeat(file_inline_max)) or {
			panic(err)
		}
	}
	mut c := Ctx.new()
	c.send_date = false
	c.out = []u8{cap: file_inline_max + 4096}
	for _ in 0 .. 2 {
		for i in 0 .. n {
			r := static_get(mut c, dir, '${i}.bin', '')
			assert r.starts_with('HTTP/1.1 200 ') && r.ends_with('${i % 10}'.repeat(64)), '${i}'
		}
	}
	assert c.fcache_bytes <= file_cache_max
	$if !windows {
		assert c.fcache.len == file_cache_max / file_inline_max
	}
}

fn test_parse_range() {
	cases := {
		'bytes=0-0':                      [i64(0), 0]
		'bytes=0-99':                     [i64(0), 99]
		'bytes=10-':                      [i64(10), 99]
		'bytes=90-500':                   [i64(90), 99]
		'bytes=-10':                      [i64(90), 99]
		'bytes=-1000':                    [i64(0), 99]
		'Bytes=1-2':                      [i64(1), 2]
		' bytes=1-2 ':                    [i64(1), 2]
		'bytes=100-':                     [range_unsatisfiable, range_unsatisfiable]
		'bytes=-0':                       [range_unsatisfiable, range_ignore]
		'bytes=5-4':                      [range_ignore, range_ignore]
		'bytes=1-2,4-5':                  [range_ignore, range_ignore]
		'bytes=-':                        [range_ignore, range_ignore]
		'bytes=a-b':                      [range_ignore, range_ignore]
		'bytes 1-2':                      [range_ignore, range_ignore]
		'lines=1-2':                      [range_ignore, range_ignore]
		'bytes=1 -2':                     [range_ignore, range_ignore]
		'bytes=99999999999999999999999-': [range_unsatisfiable, range_unsatisfiable]
	}
	for v, want in cases {
		s, e := parse_range(v, 100)
		if want[0] == range_unsatisfiable {
			assert s == range_unsatisfiable, v
		} else if want[0] == range_ignore {
			assert s == range_ignore, v
		} else {
			assert s == want[0] && e == want[1], v
		}
	}
}

fn test_etag_lists() {
	e := '"5f-1a"'
	for list in ['"5f-1a"', 'W/"5f-1a"', '"x", "5f-1a"', '"x",W/"5f-1a"', '*', ' "5f-1a" '] {
		assert etag_listed(list, e), list
	}
	for list in ['"5f-1b"', '5f-1a', '', '"5f-1a', 'W/', '"5f-1a"x'] {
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

fn test_relative_paths() {
	assert rel_path('a/b.txt', false) or { '' } == 'root/a/b.txt'
	assert rel_path('', false) or { '' } == 'root/'
	assert rel_path('a//b/', false) or { '' } == 'root/a/b'
	assert rel_path('a%20b', false) or { '' } == 'root/a b'
	assert rel_path('a%2Fb', false) or { '' } == 'root/a/b'
	assert rel_path('.well-known/x', true) or { '' } == 'root/.well-known/x'
	for bad in ['..', 'a/../b', '%2e%2e', 'a/%2E%2E/b', '.', 'a/./b', '..%2fx', 'a%00b', 'a%5cb',
		'a\\b', '%', '%2', '%g0', '.env', 'a/.git/config'] {
		assert rel_path(bad, false) == none, bad
	}
	assert rel_path('..', true) == none && rel_path('.', true) == none
}

// rand_bytes is a fixed pseudo-random sequence over the first k byte values.
fn rand_bytes(n int, k int, seed u32) []u8 {
	mut out := []u8{len: n}
	mut x := seed
	for i in 0 .. n {
		x = x * 1664525 + 1013904223
		out[i] = u8((x >> 16) % u32(k))
	}
	return out
}

fn round_trip(mut d Deflater, src []u8, label string) {
	packed := d.gzip(src) or { panic(err) }
	assert packed.len <= 10 + src.len + 5 * (src.len / max_chunk + 1) + 8, label
	back := vgzip.decompress(packed) or { panic('${label}: ${err}') }
	assert back == src, label
}

// match_len against a byte-by-byte count: a difference at every offset across the
// 8-byte words, and none up to the limit.
fn test_match_len() {
	base := rand_bytes(64, 256, 9)
	for diff in 4 .. 41 {
		for lim in [diff, diff + 1, 40, 41, 64] {
			if lim < 4 {
				continue
			}
			mut other := base.clone()
			if diff < 64 {
				other[diff] ^= 0x5a
			}
			mut want := 4
			for want < lim && base[want] == other[want] {
				want++
			}
			assert match_len(&u8(base.data), &u8(other.data), lim) == want, 'diff ${diff} lim ${lim}'
		}
	}
	same := rand_bytes(300, 256, 3)
	assert match_len(&u8(same.data), &u8(same.data), 258) == 258
}

fn test_round_trips_edge_shapes() {
	mut d := new_deflater()
	round_trip(mut d, []u8{}, 'empty')
	round_trip(mut d, [u8(7)], 'one byte')
	for n in [3, 4, 5, 257, 258, 259, 260, 1000, 70000] {
		round_trip(mut d, []u8{len: n, init: `a`}, 'run ${n}')
	}
	round_trip(mut d, 'abcabcabcabcabcabcabcabcabcabcabcabcabcabcabc'.bytes(), 'period 3')
	round_trip(mut d, '{"a":1}'.repeat(5000).bytes(), 'json repeat')
}

fn test_round_trips_across_chunks() {
	mut d := new_deflater()
	for n in [max_chunk - 1, max_chunk, max_chunk + 1, 2 * max_chunk + 7, 200000] {
		round_trip(mut d, rand_bytes(n, 256, u32(n)), 'random ${n}')
		round_trip(mut d, rand_bytes(n, 4, u32(n)), 'alphabet 4, ${n}')
	}
}

fn test_round_trips_mixed() {
	mut d := new_deflater()
	for seed in 0 .. 200 {
		n := int((u32(seed) * 2654435761) % 20000)
		k := [2, 3, 16, 64, 256][seed % 5]
		round_trip(mut d, rand_bytes(n, k, u32(seed)), 'seed ${seed}')
	}
}

fn test_round_trips_json_pages() {
	mut d := new_deflater()
	mut page := '{"items":['
	for i in 0 .. 50 {
		if i > 0 {
			page += ','
		}
		page += '{"id":${i},"name":"Item ${i * 7 % 13}","category":"tools","price":${i * 31 % 500},"quantity":${i % 9},"active":${i % 2 == 0},"tags":["sale","new"],"rating":{"score":${i % 50},"count":${i * 3}},"total":${i * 977}}'
	}
	page += '],"count":50}'
	src := page.bytes()
	round_trip(mut d, src, 'json page')
	packed := d.gzip(src)!
	assert packed.len * 4 < src.len // compresses like JSON should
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

// crc32 takes the carry-less multiplication path for 64 bytes and up where the CPU
// has it; every length and alignment around the block sizes must agree with the
// plain table method.
fn test_crc32_matches_the_table_method_at_every_length() {
	src := rand_bytes(4096 + 64, 256, 77)
	for off in [0, 1, 7, 15] {
		for n in 0 .. 1100 {
			p := unsafe { &u8(src.data) + off }
			mut c := u32(0xffffffff)
			for i in 0 .. n {
				c = crc_table[(c ^ unsafe { p[i] }) & 0xff] ^ (c >> 8)
			}
			assert crc32(p, n) == ~c, 'offset ${off} length ${n}'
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
		packed := d.gzip(src.bytes())!
		assert vgzip.decompress(packed)!.bytestr() == src
	}
}

fn test_accepts_gzip() {
	yes := ['gzip', 'gzip, br', 'br;q=1, gzip;q=0.8', 'GZIP', '*', 'identity, *;q=0.5', 'gzip;q=1.0']
	no := ['', 'br', 'gzip;q=0', 'gzip; q=0.000, *', '*;q=0.5, gzip;q=0', '*;q=0', 'gzipx', 'x-gzip',
		'gzip;q=0\t, br']
	for v in yes {
		assert accepts_gzip(v), v
	}
	for v in no {
		assert !accepts_gzip(v), v
	}
}

fn test_compressible() {
	for t in ['text/plain; charset=utf-8', 'application/json', 'application/javascript', 'image/svg+xml',
		'application/xml', 'Text/HTML'] {
		assert compressible(t), t
	}
	for t in ['image/png', 'application/octet-stream', ''] {
		assert !compressible(t), t
	}
}

fn test_middleware_compresses_when_accepted() {
	c := gz_run('GET / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip, br\r\n\r\n', big_json)!
	s := c.out.bytestr()
	assert s.contains('Content-Encoding: gzip\r\n')
	assert s.contains('Vary: Accept-Encoding\r\n')
	body_start := s.index('\r\n\r\n')? + 4
	body := c.out[body_start..]
	assert s.contains('Content-Length: ${body.len}\r\n')
	assert vgzip.decompress(body)!.bytestr() == '{"message":"${big_msg}"}'
}

fn test_middleware_passes_through() {
	plain := gz_run('GET / HTTP/1.1\r\nHost: h\r\n\r\n', big_json)!
	ps := plain.out.bytestr()
	assert !ps.contains('Content-Encoding') && ps.contains('Vary: Accept-Encoding\r\n')
	assert ps.ends_with('{"message":"${big_msg}"}')
	small := gz_run('GET / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip\r\n\r\n', small_text)!
	ss := small.out.bytestr()
	assert !ss.contains('Content-Encoding') && !ss.contains('Vary') && ss.ends_with('small')
	head := gz_run('HEAD / HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip\r\n\r\n', big_json)!
	assert head.out.bytestr().ends_with('\r\n\r\n')
}

fn test_middleware_allocates_nothing() {
	raw := 'GET /j HTTP/1.1\r\nHost: h\r\nAccept-Encoding: gzip, br\r\n\r\n'.bytes()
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
