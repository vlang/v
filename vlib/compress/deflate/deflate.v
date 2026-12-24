module deflate

import encoding.binary
import hash.adler32
import hash.crc32

pub type ChunkCallback = fn (chunk []u8, userdata voidptr) int

// max_safe_inflate_output_len returns the largest DEFLATE output limit that can be
// enforced by the callback before the history array reaches an unsafe size.
pub fn max_safe_inflate_output_len() int {
	return int(max_safe_inflate_output_len_for(i64(max_int), i64(inflate_callback_chunk_size)))
}

fn max_safe_inflate_output_len_for(max_array_len i64, callback_chunk_size i64) i64 {
	// With 64-bit `int`, ensure_cap can grow to 2^62 but doubling past it can
	// overflow. Limit accepted output to 2^62 - 1 so the callback at 2^62 aborts
	// before the next push. On 32-bit `int`, growth safely clamps at max_int;
	// leave one byte before the last callback boundary to abort there.
	if max_array_len == max_i64 {
		return max_array_len / 2
	}
	last_callback_boundary := (max_array_len / callback_chunk_size) * callback_chunk_size
	return last_callback_boundary - 1
}

// CompressFormat selects the output container around the RFC 1951 payload.
pub enum CompressFormat {
	zlib
	gzip
	raw_deflate
}

// CompressParams selects the container and the compression level.
// The level runs from 0 (stored, no compression) to 9 (most effort), with the
// same meaning as zlib's; 6 is the default.
@[params]
pub struct CompressParams {
pub:
	format CompressFormat = .zlib
	level  int            = default_compression_level
}

// default_compression_level is the level used when none is given, as in zlib.
pub const default_compression_level = 6

pub struct RawInflateResult {
pub:
	decoded  []u8
	consumed int
}

pub struct ZlibHeader {
pub:
	payload_start int = 2
}

pub struct GzipHeader {
pub mut:
	flags             u8
	payload_start     int
	extra             []u8
	filename          []u8
	comment           []u8
	modification_time u32
	operating_system  u8
}

// validate_zlib_header validates a RFC 1950 zlib header.
@[direct_array_access]
pub fn validate_zlib_header(data []u8) !ZlibHeader {
	if data.len < 2 {
		return error('invalid zlib stream: too short')
	}
	if data[0] & 0x0f != 8 {
		return error('invalid zlib stream: unsupported compression method')
	}
	if data[0] >> 4 > 7 {
		return error('invalid zlib stream: invalid compression info')
	}
	if (u32(data[0]) * 256 + u32(data[1])) % 31 != 0 {
		return error('invalid zlib stream: bad header checksum')
	}
	if data[1] & 0x20 != 0 {
		return error('invalid zlib stream: preset dictionary not supported')
	}
	return ZlibHeader{}
}

// validate_gzip_header validates a RFC 1952 gzip header and returns parsed fields.
@[direct_array_access]
pub fn validate_gzip_header(data []u8) !GzipHeader {
	if data.len < 18 {
		return error('invalid gzip stream: too short')
	}
	if data[0] != 0x1f || data[1] != 0x8b {
		return error('invalid gzip stream: bad magic')
	}
	if data[2] != 8 {
		return error('invalid gzip stream: unsupported compression method')
	}
	flg := data[3]
	if flg & 0xe0 != 0 {
		return error('invalid gzip stream: reserved flags set')
	}
	mut header := GzipHeader{
		flags:             flg
		payload_start:     10
		modification_time: binary.little_endian_u32_at(data, 4)
		operating_system:  data[9]
	}
	if flg & 0x04 != 0 {
		if header.payload_start + 2 > data.len {
			return error('invalid gzip stream: truncated extra')
		}
		xlen := int(u32(data[header.payload_start]) | u32(data[header.payload_start + 1]) << 8)
		header.payload_start += 2
		if header.payload_start + xlen > data.len {
			return error('invalid gzip stream: truncated extra')
		}
		header.extra = data[header.payload_start..header.payload_start + xlen]
		header.payload_start += xlen
	}
	if flg & 0x08 != 0 {
		for header.payload_start < data.len && data[header.payload_start] != 0 {
			header.filename << data[header.payload_start]
			header.payload_start++
		}
		header.payload_start++
	}
	if flg & 0x10 != 0 {
		for header.payload_start < data.len && data[header.payload_start] != 0 {
			header.comment << data[header.payload_start]
			header.payload_start++
		}
		header.payload_start++
	}
	if flg & 0x02 != 0 {
		if header.payload_start + 2 > data.len {
			return error('invalid gzip stream: truncated fhcrc')
		}
		expected_crc16 := u16(data[header.payload_start]) | (u16(data[header.payload_start + 1]) << 8)
		actual_crc16 := u16(crc32.sum(data[..header.payload_start]) & 0xffff)
		if actual_crc16 != expected_crc16 {
			return error('invalid gzip stream: header crc16 mismatch')
		}
		header.payload_start += 2
	}
	if header.payload_start + 8 > data.len {
		return error('invalid gzip stream: truncated payload')
	}
	return header
}

// compress compresses data as zlib, gzip, or raw DEFLATE, at `params.level`.
pub fn compress(data []u8, params CompressParams) ![]u8 {
	return match params.format {
		.zlib { zlib_wrap(data, params.level)! }
		.gzip { gzip_wrap(data, params.level)! }
		.raw_deflate { compress_level(data, params.level)! }
	}
}

// compress_zlib compresses data into a zlib stream (RFC 1950) at the default level.
pub fn compress_zlib(data []u8) ![]u8 {
	return zlib_wrap(data, default_compression_level)!
}

// compress_gzip compresses data into a gzip stream (RFC 1952) at the default level.
pub fn compress_gzip(data []u8) ![]u8 {
	return gzip_wrap(data, default_compression_level)!
}

// compress_raw compresses data to a raw RFC 1951 DEFLATE stream at the default level.
pub fn compress_raw(data []u8) ![]u8 {
	return compress_level(data, default_compression_level)!
}

fn zlib_wrap(data []u8, level int) ![]u8 {
	mut payload := compress_level(data, level)!
	defer {
		unsafe { payload.free() }
	}
	// FLG carries the level class (RFC 1950 FLEVEL) and a check value that
	// makes CMF*256+FLG a multiple of 31.
	flevel := match true {
		level < 2 { u8(0) }
		level < 6 { u8(1) }
		level == 6 { u8(2) }
		else { u8(3) }
	}
	cmf := u8(0x78) // CM=8 deflate, CINFO=7 (32K window)
	mut flg := flevel << 6
	flg += u8(31 - (u32(cmf) * 256 + u32(flg)) % 31) % 31
	mut out := []u8{cap: 2 + payload.len + 4}
	out << cmf
	out << flg
	out << payload
	out << binary.big_endian_get_u32(adler32.sum(data))
	return out
}

fn gzip_wrap(data []u8, level int) ![]u8 {
	mut payload := compress_level(data, level)!
	defer {
		unsafe { payload.free() }
	}
	// XFL: 2 for maximum compression, 4 for the fastest (RFC 1952).
	xfl := match level {
		9 { u8(2) }
		1 { u8(4) }
		else { u8(0) }
	}
	mut out := []u8{cap: 10 + payload.len + 8}
	// 10-byte gzip header: ID1 ID2 CM FLG MTIME(4) XFL OS
	out << [u8(0x1f), 0x8b, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, xfl, 0xff]
	out << payload
	out << binary.little_endian_get_u32(crc32.sum(data))
	out << binary.little_endian_get_u32(u32(data.len))
	return out
}

// decompress decompresses a zlib (RFC 1950), gzip (RFC 1952), or raw DEFLATE (RFC 1951) stream.
// The format is auto-detected.
pub fn decompress(data []u8) ![]u8 {
	if data.len >= 2 {
		// gzip magic: 0x1f 0x8b
		if data[0] == 0x1f && data[1] == 0x8b {
			return decompress_gzip(data)
		}
		// zlib: CM=8 and header checksum passes
		if data[0] & 0x0f == 8 && (u32(data[0]) * 256 + u32(data[1])) % 31 == 0 {
			return decompress_zlib(data)
		}
	}
	// raw DEFLATE
	return inflate(data)
}

// decompress_zlib decompresses a zlib stream (RFC 1950).
// It returns the decompressed bytes in a new array.
pub fn decompress_zlib(data []u8) ![]u8 {
	header := validate_zlib_header(data)!
	if data.len < 6 {
		return error('invalid zlib stream: too short')
	}
	payload := data[header.payload_start..data.len - 4]
	expected := binary.big_endian_u32_at(data, data.len - 4)
	res := inflate_with_consumed(payload)!
	if res.consumed != payload.len {
		return error('invalid zlib stream: trailing data before adler32')
	}
	decoded := res.decoded
	if adler32.sum(decoded) != expected {
		return error('invalid zlib stream: adler32 mismatch')
	}
	return decoded
}

// decompress_gzip decompresses all members of a gzip stream (RFC 1952).
// It returns the concatenated decompressed bytes in a new array.
pub fn decompress_gzip(data []u8) ![]u8 {
	mut output := []u8{}
	mut offset := 0
	for {
		member := data[offset..]
		header := validate_gzip_header(member)!
		res := inflate_with_consumed(member[header.payload_start..member.len - 8])!
		offset += validate_gzip_trailer(member, header.payload_start + res.consumed,
			crc32.sum(res.decoded), u64(res.decoded.len))!
		output << res.decoded
		if offset == data.len {
			return output
		}
	}
	return output
}

fn validate_gzip_trailer(member []u8, trailer_start int, crc u32, size u64) !int {
	member_end := trailer_start + 8
	if member_end > member.len {
		return error('invalid gzip stream: truncated trailer')
	}
	if member_end < member.len && (member[member_end] != 0x1f
		|| (member_end + 1 < member.len && member[member_end + 1] != 0x8b)) {
		return error('invalid gzip stream: trailing data before trailer')
	}
	expected_crc := binary.little_endian_u32_at(member, trailer_start)
	expected_size := binary.little_endian_u32_at(member, trailer_start + 4)
	if crc != expected_crc {
		return error('invalid gzip stream: crc32 mismatch')
	}
	if u32(size) != expected_size {
		return error('invalid gzip stream: size mismatch')
	}
	return member_end
}

// decompress_raw_with_consumed decompresses raw RFC 1951 DEFLATE data and tracks consumed bytes.
pub fn decompress_raw_with_consumed(data []u8) !RawInflateResult {
	res := inflate_with_consumed(data)!
	return RawInflateResult{
		decoded:  res.decoded
		consumed: res.consumed
	}
}

// decompress_raw_bounded decompresses raw RFC 1951 DEFLATE data like
// `decompress_raw_with_consumed`, but fails as soon as the output would exceed
// `limit` bytes. A hostile stream therefore cannot make it allocate much more
// than `limit` plus one 32 KiB chunk, whatever it expands to.
pub fn decompress_raw_bounded(data []u8, limit int) !RawInflateResult {
	if limit < 0 {
		return error('inflate: negative output limit')
	}
	mut sink := BoundedSink{
		limit: limit
	}
	res := inflate_with_callback(data, bounded_sink_collect, &sink)!
	if res.aborted {
		return error('inflate: output exceeds ${limit} bytes')
	}
	return RawInflateResult{
		decoded:  sink.out
		consumed: res.consumed
	}
}

struct BoundedSink {
	limit int
mut:
	seen    int
	out     []u8
	aborted bool
}

// bounded_sink_collect keeps accepted chunks until the limit would be exceeded.
fn bounded_sink_collect(chunk []u8, userdata voidptr) int {
	mut sink := &BoundedSink(userdata)
	if sink.seen + chunk.len > sink.limit {
		sink.aborted = true
		return 0
	}
	sink.seen += chunk.len
	sink.out << chunk
	return chunk.len
}

// CallbackResult reports what a callback decompression delivered and how much
// input it consumed.
pub struct CallbackResult {
pub:
	delivered int
	consumed  int
}

// decompress_with_callback decompresses a zlib/gzip/raw stream (RFC 1950, RFC 1952) using a callback for chunked delivery.
// The callback receives chunks of decompressed data and should return the chunk length to continue, or 0 to abort.
// Returns the number of bytes delivered. If the callback aborts, unread data and trailers are not validated.
// Only the DEFLATE window and one output chunk are kept in memory.
pub fn decompress_with_callback(data []u8, cb ChunkCallback, userdata voidptr) !int {
	return decompress_with_callback_and_consumed(data, cb, userdata)!.delivered
}

// decompress_with_callback_and_consumed is decompress_with_callback, but also
// reports how many input bytes the stream consumed, so a caller can detect
// trailing data by comparing it with data.len.
pub fn decompress_with_callback_and_consumed(data []u8, cb ChunkCallback, userdata voidptr) !CallbackResult {
	if data.len >= 2 {
		// gzip magic: 0x1f 0x8b
		if data[0] == 0x1f && data[1] == 0x8b {
			return decompress_gzip_with_callback(data, cb, userdata)
		}
		// zlib: CM=8 and header checksum passes
		if data[0] & 0x0f == 8 && (u32(data[0]) * 256 + u32(data[1])) % 31 == 0 {
			return decompress_zlib_with_callback(data, cb, userdata)
		}
	}
	return decompress_raw_with_callback(data, cb, userdata)
}

// decompress_raw_with_callback decompresses a raw RFC 1951 DEFLATE stream like
// decompress_with_callback_and_consumed, but never detects a zlib or gzip
// container: such data is decoded as raw DEFLATE. Containers that hold raw DEFLATE,
// like ZIP, need it.
pub fn decompress_raw_with_callback(data []u8, cb ChunkCallback, userdata voidptr) !CallbackResult {
	res := inflate_with_callback(data, cb, userdata)!
	return CallbackResult{
		delivered: res.delivered
		consumed:  res.consumed
	}
}

// zlib_checksum keeps the running Adler-32 of a zlib payload while forwarding
// chunks to the caller's callback.
struct ZlibChecksum {
	cb       ChunkCallback @[required]
	userdata voidptr
mut:
	adler u32
}

fn zlib_checksum_chunk(chunk []u8, userdata voidptr) int {
	mut checksum := &ZlibChecksum(userdata)
	n := checksum.cb(chunk, checksum.userdata)
	if n != chunk.len {
		return n
	}
	checksum.adler = adler32.update(checksum.adler, chunk)
	return n
}

// gzip_member_checksum keeps the running CRC-32 and size of one gzip member
// while forwarding chunks to the caller's callback.
struct GzipMemberChecksum {
	cb       ChunkCallback @[required]
	userdata voidptr
mut:
	crc  u32
	size u64
}

const crc32_table = crc32.new(crc32.ieee)

fn gzip_checksum_chunk(chunk []u8, userdata voidptr) int {
	mut checksum := &GzipMemberChecksum(userdata)
	n := checksum.cb(chunk, checksum.userdata)
	if n != chunk.len {
		return n
	}
	checksum.crc = crc32_table.update(checksum.crc, chunk)
	checksum.size += u64(chunk.len)
	return n
}

fn decompress_zlib_with_callback(data []u8, cb ChunkCallback, userdata voidptr) !CallbackResult {
	header := validate_zlib_header(data)!
	if data.len < 6 {
		return error('invalid zlib stream: too short')
	}
	payload := data[header.payload_start..data.len - 4]
	expected := binary.big_endian_u32_at(data, data.len - 4)
	mut checksum := ZlibChecksum{
		cb:       cb
		userdata: userdata
		adler:    u32(1)
	}
	res := inflate_with_callback(payload, zlib_checksum_chunk, &checksum)!
	if res.aborted {
		return CallbackResult{
			delivered: res.delivered
			consumed:  header.payload_start + res.consumed
		}
	}
	if res.consumed != payload.len {
		return error('invalid zlib stream: trailing data before adler32')
	}
	if checksum.adler != expected {
		return error('invalid zlib stream: adler32 mismatch')
	}
	return CallbackResult{
		delivered: res.delivered
		consumed:  data.len
	}
}

fn decompress_gzip_with_callback(data []u8, cb ChunkCallback, userdata voidptr) !CallbackResult {
	mut offset := 0
	mut delivered := 0
	for {
		member := data[offset..]
		header := validate_gzip_header(member)!
		mut checksum := GzipMemberChecksum{
			cb:       cb
			userdata: userdata
		}
		res := inflate_with_callback(member[header.payload_start..member.len - 8],
			gzip_checksum_chunk, &checksum)!
		delivered += res.delivered
		if res.aborted {
			return CallbackResult{
				delivered: delivered
				consumed:  offset + header.payload_start + res.consumed
			}
		}
		member_size := validate_gzip_trailer(member, header.payload_start + res.consumed,
			checksum.crc, checksum.size)!
		offset += member_size
		if offset == data.len {
			return CallbackResult{
				delivered: delivered
				consumed:  offset
			}
		}
	}
	return CallbackResult{
		delivered: delivered
		consumed:  offset
	}
}

// OutputLimitExceeded is returned when a bounded decompression would produce
// more than the requested number of output bytes.
pub struct OutputLimitExceeded {
	Error
pub:
	limit int
}

// msg returns the error message.
pub fn (e OutputLimitExceeded) msg() string {
	return 'inflate: output exceeds ${e.limit} bytes'
}

// validate_output_limit rejects limits that bounded decompression cannot enforce.
fn validate_output_limit(limit int) ! {
	if limit < 0 {
		return error('inflate: negative output limit')
	}
	max := max_safe_inflate_output_len()
	if limit > max {
		return error('inflate: output limit ${limit} exceeds the maximum of ${max} bytes')
	}
}

// decompress_bounded decompresses a zlib (RFC 1950), gzip (RFC 1952), or raw
// DEFLATE (RFC 1951) stream like `decompress`, but fails with
// OutputLimitExceeded as soon as the output would exceed `limit` bytes.
// The format is auto-detected.
pub fn decompress_bounded(data []u8, limit int) ![]u8 {
	validate_output_limit(limit)!
	mut sink := BoundedSink{
		limit: limit
	}
	decompress_with_callback(data, bounded_sink_collect, &sink)!
	if sink.aborted {
		return OutputLimitExceeded{
			limit: limit
		}
	}
	return sink.out
}

// decompress_zlib_bounded decompresses a zlib stream (RFC 1950) like
// `decompress_zlib`, but fails with OutputLimitExceeded as soon as the output
// would exceed `limit` bytes.
pub fn decompress_zlib_bounded(data []u8, limit int) ![]u8 {
	validate_output_limit(limit)!
	mut sink := BoundedSink{
		limit: limit
	}
	decompress_zlib_with_callback(data, bounded_sink_collect, &sink)!
	if sink.aborted {
		return OutputLimitExceeded{
			limit: limit
		}
	}
	return sink.out
}

// decompress_gzip_bounded decompresses all members of a gzip stream (RFC 1952)
// like `decompress_gzip`, but fails with OutputLimitExceeded as soon as the
// output would exceed `limit` bytes. The limit is cumulative across members.
pub fn decompress_gzip_bounded(data []u8, limit int) ![]u8 {
	validate_output_limit(limit)!
	mut sink := BoundedSink{
		limit: limit
	}
	decompress_gzip_with_callback(data, bounded_sink_collect, &sink)!
	if sink.aborted {
		return OutputLimitExceeded{
			limit: limit
		}
	}
	return sink.out
}

fn bit_reverse(v u32, n int) u32 {
	mut r := u32(0)
	mut val := v
	for _ in 0 .. n {
		r = (r << 1) | (val & 1)
		val >>= 1
	}
	return r
}
