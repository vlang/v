// Bounded one-shot decompression: the output cap must hold for every format,
// across gzip members, and exactly at the limit.
import compress.deflate

const bomb_size = 1 << 20 // 1 MiB

// bomb returns 1 MiB of one byte, which DEFLATE encodes as a few hundred matches.
fn bomb() []u8 {
	return []u8{len: bomb_size, init: u8(0x5a)}
}

fn test_compressed_bomb_is_tiny_compared_to_its_expansion() {
	plain := bomb()
	raw := deflate.compress_raw(plain)!
	z := deflate.compress_zlib(plain)!
	g := deflate.compress_gzip(plain)!
	for stream in [raw, z, g] {
		assert stream.len * 64 < plain.len, '${stream.len} bytes for ${plain.len} bytes of output is not a bomb'
	}
}

fn test_exact_limit_succeeds_for_every_format() {
	plain := bomb()
	raw := deflate.compress_raw(plain)!
	z := deflate.compress_zlib(plain)!
	g := deflate.compress_gzip(plain)!

	raw_out := deflate.decompress_bounded(raw, plain.len)!
	assert raw_out == plain

	z_out := deflate.decompress_zlib_bounded(z, plain.len)!
	assert z_out == plain
	auto_z_out := deflate.decompress_bounded(z, plain.len)!
	assert auto_z_out == plain

	g_out := deflate.decompress_gzip_bounded(g, plain.len)!
	assert g_out == plain
	auto_g_out := deflate.decompress_bounded(g, plain.len)!
	assert auto_g_out == plain
}

fn test_one_byte_under_the_limit_fails() {
	plain := bomb()
	raw := deflate.compress_raw(plain)!
	z := deflate.compress_zlib(plain)!
	g := deflate.compress_gzip(plain)!
	limit := plain.len - 1
	expected := 'inflate: output exceeds ${limit} bytes'

	if _ := deflate.decompress_bounded(raw, limit) {
		assert false, 'the raw stream must not fit in ${limit} bytes'
	} else {
		assert err is deflate.OutputLimitExceeded
		assert err.msg() == expected
	}
	if _ := deflate.decompress_zlib_bounded(z, limit) {
		assert false, 'the zlib stream must not fit in ${limit} bytes'
	} else {
		assert err is deflate.OutputLimitExceeded
		assert err.msg() == expected
	}
	if _ := deflate.decompress_gzip_bounded(g, limit) {
		assert false, 'the gzip stream must not fit in ${limit} bytes'
	} else {
		assert err is deflate.OutputLimitExceeded
		assert err.msg() == expected
	}
}

fn test_gzip_limit_is_cumulative_across_members() {
	member_plain := []u8{len: 1 << 16, init: u8(9)}
	first := deflate.compress_gzip(member_plain)!
	second := deflate.compress_gzip(member_plain)!
	mut two := []u8{cap: first.len + second.len}
	two << first
	two << second
	total := member_plain.len * 2

	// Every member fits in its own size ...
	first_out := deflate.decompress_gzip_bounded(first, member_plain.len)!
	assert first_out.len == member_plain.len
	// ... and both fit in the total.
	total_out := deflate.decompress_gzip_bounded(two, total)!
	assert total_out.len == total

	// A cap between one member and the total fails, although each member alone
	// fits: the limit counts the members together, not one at a time.
	between := member_plain.len + member_plain.len / 2
	if _ := deflate.decompress_gzip_bounded(two, between) {
		assert false, 'the cap must be cumulative across gzip members'
	} else {
		assert err is deflate.OutputLimitExceeded
	}
	// A cap of exactly one member fails too, because the second member has output.
	if _ := deflate.decompress_gzip_bounded(two, member_plain.len) {
		assert false, 'the second member must not get a fresh budget'
	} else {
		assert err is deflate.OutputLimitExceeded
	}
}

fn test_zero_limit_allows_only_empty_output() {
	empty := []u8{}
	raw := deflate.compress_raw(empty)!
	z := deflate.compress_zlib(empty)!
	g := deflate.compress_gzip(empty)!
	assert deflate.decompress_bounded(raw, 0)!.len == 0
	assert deflate.decompress_zlib_bounded(z, 0)!.len == 0
	assert deflate.decompress_gzip_bounded(g, 0)!.len == 0

	one := [u8(1)]
	raw_one := deflate.compress_raw(one)!
	z_one := deflate.compress_zlib(one)!
	g_one := deflate.compress_gzip(one)!
	for stream in [raw_one, z_one, g_one] {
		if _ := deflate.decompress_bounded(stream, 0) {
			assert false, 'a non-empty payload must not fit in 0 bytes'
		} else {
			assert err is deflate.OutputLimitExceeded
		}
	}
	if _ := deflate.decompress_zlib_bounded(z_one, 0) {
		assert false, 'a non-empty zlib payload must not fit in 0 bytes'
	} else {
		assert err is deflate.OutputLimitExceeded
	}
	if _ := deflate.decompress_gzip_bounded(g_one, 0) {
		assert false, 'a non-empty gzip payload must not fit in 0 bytes'
	} else {
		assert err is deflate.OutputLimitExceeded
	}
}

fn test_negative_and_oversized_limits_are_rejected() {
	plain := []u8{len: 16}
	raw := deflate.compress_raw(plain)!
	for limit in [-1, deflate.max_safe_inflate_output_len() + 1] {
		if _ := deflate.decompress_bounded(raw, limit) {
			assert false, 'limit ${limit} must be rejected'
		} else {
			assert err.msg().contains('output limit')
			if err is deflate.OutputLimitExceeded {
				assert false, 'limit ${limit} is rejected, not exceeded'
			}
		}
	}
	z := deflate.compress_zlib(plain)!
	if _ := deflate.decompress_zlib_bounded(z, -1) {
		assert false, 'a negative zlib limit must be rejected'
	} else {
		assert err.msg().contains('output limit')
	}
	g := deflate.compress_gzip(plain)!
	if _ := deflate.decompress_gzip_bounded(g, -1) {
		assert false, 'a negative gzip limit must be rejected'
	} else {
		assert err.msg().contains('output limit')
	}
}

fn test_exact_limit_still_validates_the_trailer() {
	plain := []u8{len: 4096, init: u8(3)}

	z := deflate.compress_zlib(plain)!
	mut bad_z := z.clone()
	bad_z[bad_z.len - 1] ^= 0xff // adler32
	if _ := deflate.decompress_zlib_bounded(bad_z, plain.len) {
		assert false, 'a corrupted adler32 must not be accepted'
	} else {
		assert err.msg() == 'invalid zlib stream: adler32 mismatch'
	}

	// One byte inserted before the adler32 is trailing data, not output.
	mut trailing := []u8{cap: z.len + 1}
	trailing << z[..z.len - 4]
	trailing << u8(0xaa)
	trailing << z[z.len - 4..]
	if _ := deflate.decompress_zlib_bounded(trailing, plain.len) {
		assert false, 'trailing data must not be accepted'
	} else {
		assert err.msg() == 'invalid zlib stream: trailing data before adler32'
	}

	g := deflate.compress_gzip(plain)!
	mut bad_g := g.clone()
	bad_g[bad_g.len - 8] ^= 0xff // crc32
	if _ := deflate.decompress_gzip_bounded(bad_g, plain.len) {
		assert false, 'a corrupted crc32 must not be accepted'
	} else {
		assert err.msg() == 'invalid gzip stream: crc32 mismatch'
	}
}

fn append_raw_chunk(chunk []u8, userdata voidptr) int {
	mut out := unsafe { &[]u8(userdata) }
	out << chunk
	return chunk.len
}

fn test_raw_callback_reports_trailing_data() {
	plain := 'raw callback payload '.repeat(4000).bytes()
	raw := deflate.compress_raw(plain)!
	mut data := raw.clone()
	data << 'JUNKJUNK'.bytes()
	mut out := []u8{}
	res := deflate.decompress_raw_with_callback(data, append_raw_chunk, &out)!
	assert out == plain
	assert res.delivered == plain.len
	assert res.consumed == raw.len
}

fn test_raw_callback_does_not_detect_containers() {
	plain := 'raw callback payload '.repeat(100).bytes()
	for data in [deflate.compress_zlib(plain)!, deflate.compress_gzip(plain)!] {
		mut out := []u8{}
		deflate.decompress_raw_with_callback(data, append_raw_chunk, &out) or { continue }
		assert out != plain
	}
}
