module lzma

import crypto.sha256
import hash.crc32

// .xz container and LZMA2 chunk decoding, following the .xz file format
// specification (https://tukaani.org/xz/xz-file-format.txt) and the LZMA SDK's
// Lzma2Dec. Only the LZMA2 filter is supported; BCJ/delta filter chains are
// reported as unsupported.

const xz_footer_magic = [u8(0x59), 0x5a] // "YZ"
const xz_filter_lzma2 = u64(0x21)

// LZMA2 chunk limits from the .xz specification.
const lzma2_max_uncompressed = 1 << 21 // 2 MiB, an LZMA chunk's unpack size
const lzma2_max_compressed = 1 << 16 // 64 KiB, an LZMA chunk's pack size
const lzma2_max_raw = 1 << 16 // 64 KiB, an uncompressed chunk's size
const lzma2_max_dict_size = u64(0xFFFFFFFF) // 4 GiB

const lzma2_lclp_max = 4

// .xz uses CRC-64/XZ: reflected, polynomial 0xC96C5795D7870F42, with all-ones
// initial and final values. hash.crc64 implements CRC-64/ECMA-182 (MSB-first,
// zero initial value), which is a different checksum, so the .xz variant is
// implemented here.
const xz_crc64_poly = u64(0xC96C5795D7870F42)

fn xz_crc64_make_table() []u64 {
	mut table := []u64{len: 256}
	for i in 0 .. 256 {
		mut crc := u64(i)
		for _ in 0 .. 8 {
			if crc & 1 != 0 {
				crc = (crc >> 1) ^ xz_crc64_poly
			} else {
				crc >>= 1
			}
		}
		table[i] = crc
	}
	return table
}

const xz_crc64_table = xz_crc64_make_table()

fn xz_crc64(data []u8) u64 {
	mut crc := u64(0xFFFFFFFFFFFFFFFF)
	for b in data {
		crc = xz_crc64_table[u8(crc) ^ b] ^ (crc >> 8)
	}
	return ~crc
}

// xz_check_size returns the size of the Check field for a stream check type.
fn xz_check_size(check u8) int {
	return match check {
		0x00 { 0 }
		0x01, 0x02, 0x03 { 4 }
		0x04, 0x05, 0x06 { 8 }
		0x07, 0x08, 0x09 { 16 }
		0x0a, 0x0b, 0x0c { 32 }
		0x0d, 0x0e, 0x0f { 64 }
		else { -1 }
	}
}

fn xz_check_supported(check u8) bool {
	return check in [u8(0x00), 0x01, 0x04, 0x0a]
}

fn xz_u32le(data []u8) u32 {
	return u32(data[0]) | u32(data[1]) << 8 | u32(data[2]) << 16 | u32(data[3]) << 24
}

fn xz_u64le(data []u8) u64 {
	return u64(xz_u32le(data)) | u64(xz_u32le(data[4..8])) << 32
}

// XzReader walks a byte slice with bound-checked reads.
struct XzReader {
	data []u8
mut:
	pos int
}

// read_vli reads a variable-length integer: up to nine bytes holding 63 bits,
// with the high bit of every non-final byte set.
fn (mut r XzReader) read_vli() !u64 {
	mut value := u64(0)
	mut shift := 0
	for i in 0 .. 9 {
		if r.pos >= r.data.len {
			return error('invalid xz stream: truncated variable-length integer')
		}
		b := r.data[r.pos]
		r.pos++
		value |= u64(b & 0x7f) << shift
		if b & 0x80 == 0 {
			if i > 0 && b == 0 {
				return error('invalid xz stream: non-minimal variable-length integer')
			}
			return value
		}
		shift += 7
	}
	return error('invalid xz stream: variable-length integer is too long')
}

// XzRecord is one Index record: the sizes of one Block.
struct XzRecord {
	unpadded_size     u64
	uncompressed_size u64
}

struct XzBlock {
	data   []u8
	record XzRecord
}

// decode_xz decodes an .xz container holding LZMA2-compressed blocks.
fn decode_xz(input []u8, memlimit u64) ![]u8 {
	if input.len == 0 {
		return error('invalid xz stream: empty input')
	}
	mut out := []u8{}
	mut r := XzReader{
		data: input
	}
	mut streams := 0
	for r.pos < r.data.len {
		if streams > 0 {
			// Stream Padding: zero or more groups of four null bytes.
			for r.pos + 4 <= r.data.len && r.data[r.pos] == 0 && r.data[r.pos + 1] == 0
				&& r.data[r.pos + 2] == 0 && r.data[r.pos + 3] == 0 {
				r.pos += 4
			}
			if r.pos == r.data.len {
				break
			}
		}
		if r.data[r.pos] == 0 {
			return error('invalid xz stream: stream padding is not a multiple of four null bytes')
		}
		// Prior streams remain in the result while the next dictionary is active.
		remaining := memlimit - u64(out.len)
		stream := xz_parse_stream(mut r, remaining)!
		check_output_growth(out.len, stream.len, memlimit)!
		out << stream
		streams++
	}
	if streams == 0 {
		return error('invalid xz stream: no stream found')
	}
	return out
}

// xz_parse_stream decodes one Stream and advances the reader past its footer.
// Stream Padding and further Streams are handled by decode_xz.
fn xz_parse_stream(mut r XzReader, memlimit u64) ![]u8 {
	if r.pos + 12 > r.data.len {
		return error('invalid xz stream: truncated stream header')
	}
	header := r.data[r.pos..r.pos + 12].clone()
	for i in 0 .. xz_magic.len {
		if header[i] != xz_magic[i] {
			return error('invalid xz stream: bad magic bytes')
		}
	}
	flags := header[6..8]
	if flags[0] != 0 {
		return error('invalid xz stream: unsupported stream flags')
	}
	if flags[1] & 0xf0 != 0 {
		return error('invalid xz stream: reserved stream flags are set')
	}
	check_type := flags[1] & 0x0f
	if !xz_check_supported(check_type) {
		return error('invalid xz stream: unsupported check type ${check_type}')
	}
	if xz_u32le(header[8..12]) != crc32.sum(flags) {
		return error('invalid xz stream: stream header CRC32 mismatch')
	}
	r.pos += 12

	mut stream_out := []u8{}
	mut records := []XzRecord{}
	for {
		if r.pos >= r.data.len {
			return error('invalid xz stream: truncated before index')
		}
		if r.data[r.pos] == 0 {
			break // Index Indicator
		}
		remaining := memlimit - u64(stream_out.len)
		block := xz_parse_block(mut r, check_type, remaining)!
		check_output_growth(stream_out.len, block.data.len, memlimit)!
		stream_out << block.data
		records << block.record
	}

	// Index
	index_start := r.pos
	r.pos++ // Index Indicator
	record_count := r.read_vli()!
	if record_count > u64(max_int) || record_count > u64(r.data.len - r.pos) / 2 {
		return error('invalid xz stream: truncated index')
	}
	mut index_records := []XzRecord{cap: int(record_count)}
	for _ in 0 .. record_count {
		unpadded := r.read_vli()!
		uncompressed := r.read_vli()!
		index_records << XzRecord{
			unpadded_size:     unpadded
			uncompressed_size: uncompressed
		}
	}
	for (r.pos - index_start) % 4 != 0 {
		if r.pos >= r.data.len {
			return error('invalid xz stream: truncated index')
		}
		if r.data[r.pos] != 0 {
			return error('invalid xz stream: index padding is not zero')
		}
		r.pos++
	}
	if r.pos + 4 > r.data.len {
		return error('invalid xz stream: truncated index CRC32')
	}
	if xz_u32le(r.data[r.pos..r.pos + 4]) != crc32.sum(r.data[index_start..r.pos]) {
		return error('invalid xz stream: index CRC32 mismatch')
	}
	index_size := r.pos + 4 - index_start
	r.pos += 4

	if index_records.len != records.len {
		return error('invalid xz stream: index has ${index_records.len} records for ${records.len} blocks')
	}
	for i in 0 .. records.len {
		if index_records[i].unpadded_size != records[i].unpadded_size {
			return error('invalid xz stream: index unpadded size mismatch for block ${i}')
		}
		if index_records[i].uncompressed_size != records[i].uncompressed_size {
			return error('invalid xz stream: index uncompressed size mismatch for block ${i}')
		}
	}

	// Stream Footer
	if r.pos + 12 > r.data.len {
		return error('invalid xz stream: truncated stream footer')
	}
	footer := r.data[r.pos..r.pos + 12].clone()
	if xz_u32le(footer[0..4]) != crc32.sum(footer[4..10]) {
		return error('invalid xz stream: stream footer CRC32 mismatch')
	}
	backward_size := xz_u32le(footer[4..8])
	if (u64(backward_size) + 1) * 4 != u64(index_size) {
		return error('invalid xz stream: backward size does not match the index size')
	}
	if footer[8] != flags[0] || footer[9] != flags[1] {
		return error('invalid xz stream: stream flags differ between header and footer')
	}
	if footer[10] != xz_footer_magic[0] || footer[11] != xz_footer_magic[1] {
		return error('invalid xz stream: bad footer magic bytes')
	}
	r.pos += 12
	return stream_out
}

// xz_parse_block decodes one Block, including its header, compressed data,
// padding and check field.
fn xz_parse_block(mut r XzReader, check_type u8, memlimit u64) !XzBlock {
	block_start := r.pos
	if r.pos >= r.data.len {
		return error('invalid xz stream: truncated block header')
	}
	header_size := (int(r.data[r.pos]) + 1) * 4
	if r.pos + header_size > r.data.len {
		return error('invalid xz stream: truncated block header')
	}
	if header_size < 8 {
		return error('invalid xz stream: block header is too small')
	}
	header := r.data[r.pos..r.pos + header_size].clone()
	body := header[..header_size - 4]
	if xz_u32le(header[header_size - 4..]) != crc32.sum(body) {
		return error('invalid xz stream: block header CRC32 mismatch')
	}

	mut hr := XzReader{
		data: body
		pos:  1
	}
	flags := body[hr.pos]
	hr.pos++
	if flags & 0x3c != 0 {
		return error('invalid xz stream: reserved block flags are set')
	}
	filter_count := int(flags & 0x03) + 1
	mut compressed_size := u64(0)
	mut has_compressed_size := false
	if flags & 0x40 != 0 {
		compressed_size = hr.read_vli()!
		has_compressed_size = true
		if compressed_size == 0 {
			return error('invalid xz stream: compressed size must not be zero')
		}
	}
	mut uncompressed_size := u64(0)
	mut has_uncompressed_size := false
	if flags & 0x80 != 0 {
		uncompressed_size = hr.read_vli()!
		has_uncompressed_size = true
	}
	mut filter_ids := []u64{}
	mut lzma2_properties := []u8{}
	for _ in 0 .. filter_count {
		id := hr.read_vli()!
		props_size := hr.read_vli()!
		if props_size > u64(hr.data.len - hr.pos) {
			return error('invalid xz stream: truncated filter properties')
		}
		filter_props := hr.data[hr.pos..hr.pos + int(props_size)].clone()
		hr.pos += int(props_size)
		filter_ids << id
		if id == xz_filter_lzma2 {
			lzma2_properties = filter_props.clone()
		}
	}
	for hr.pos < hr.data.len {
		if hr.data[hr.pos] != 0 {
			return error('invalid xz stream: block header padding is not zero')
		}
		hr.pos++
	}

	if filter_ids.len != 1 || filter_ids[0] != xz_filter_lzma2 {
		mut ids := []string{cap: filter_ids.len}
		for id in filter_ids {
			ids << '0x${id.hex()}'
		}
		return error('invalid xz stream: unsupported filter chain [${ids.join(', ')}]: only the LZMA2 filter (0x21) is supported')
	}
	if lzma2_properties.len != 1 {
		return error('invalid xz stream: LZMA2 filter properties must be one byte')
	}
	prop := lzma2_properties[0]
	if prop & 0xc0 != 0 {
		return error('invalid xz stream: reserved LZMA2 property bits are set')
	}
	if prop > 40 {
		return error('invalid xz stream: LZMA2 dictionary size is too big')
	}
	dict_size_u64 := if prop == 40 {
		lzma2_max_dict_size
	} else {
		u64(2 + (prop & 1)) << (int(prop) / 2 + 11)
	}
	if dict_size_u64 > u64(max_int) {
		return error('invalid xz stream: LZMA2 dictionary size ${dict_size_u64} is too large for this platform')
	}
	dict_size := int(dict_size_u64)
	if u64(dict_size) > memlimit {
		return error('lzma: dictionary size ${dict_size} exceeds memlimit ${memlimit}')
	}

	r.pos += header_size
	if has_compressed_size && compressed_size > u64(r.data.len - r.pos) {
		return error('invalid xz stream: truncated compressed data')
	}
	mut lzma2 := Lzma2Result{}
	if has_compressed_size {
		csize := int(compressed_size)
		lzma2 = decode_lzma2_ex(r.data[r.pos..r.pos + csize], dict_size, memlimit)!
		if lzma2.consumed != csize {
			return error('invalid xz stream: compressed size does not match the LZMA2 stream size')
		}
	} else {
		lzma2 = decode_lzma2_ex(r.data[r.pos..], dict_size, memlimit)!
	}
	r.pos += lzma2.consumed
	if has_uncompressed_size && uncompressed_size != u64(lzma2.out.len) {
		return error('invalid xz stream: uncompressed size does not match the decoded size')
	}

	// Block Padding
	for (r.pos - block_start) % 4 != 0 {
		if r.pos >= r.data.len {
			return error('invalid xz stream: truncated block padding')
		}
		if r.data[r.pos] != 0 {
			return error('invalid xz stream: block padding is not zero')
		}
		r.pos++
	}

	// Check
	check_size := xz_check_size(check_type)
	if r.pos + check_size > r.data.len {
		return error('invalid xz stream: truncated check field')
	}
	check := r.data[r.pos..r.pos + check_size].clone()
	match check_type {
		0x00 {}
		0x01 {
			if xz_u32le(check) != crc32.sum(lzma2.out) {
				return error('invalid xz stream: block CRC32 mismatch')
			}
		}
		0x04 {
			if xz_u64le(check) != xz_crc64(lzma2.out) {
				return error('invalid xz stream: block CRC64 mismatch')
			}
		}
		0x0a {
			if check != sha256.sum(lzma2.out) {
				return error('invalid xz stream: block SHA-256 mismatch')
			}
		}
		else {
			return error('invalid xz stream: unsupported check type ${check_type}')
		}
	}
	r.pos += check_size

	return XzBlock{
		data:   lzma2.out
		record: XzRecord{
			unpadded_size:     u64(header_size + lzma2.consumed + check_size)
			uncompressed_size: u64(lzma2.out.len)
		}
	}
}

// Lzma2Result is the output of an LZMA2 chunk stream plus the number of input
// bytes consumed up to and including the end marker.
struct Lzma2Result {
	out      []u8
	consumed int
}

// decode_lzma2 decodes a bare LZMA2 chunk stream (dictionary size supplied
// out of band, as in an .xz block).
fn decode_lzma2(input []u8, dict_size int, memlimit u64) ![]u8 {
	return decode_lzma2_ex(input, dict_size, memlimit)!.out
}

// lzma2_dict_size validates a dictionary size: LZMA2 uses at least 4 KiB and
// at most 4 GiB.
fn lzma2_dict_size(dict_size int) !int {
	if dict_size < 0 {
		return error('invalid lzma2 stream: negative dictionary size')
	}
	size := if dict_size < min_dict_size { min_dict_size } else { dict_size }
	if u64(size) > lzma2_max_dict_size {
		return error('invalid lzma2 stream: dictionary size ${size} is bigger than 4 GiB')
	}
	return size
}

// lzma2_props parses an LZMA2 LZMA-chunk properties byte. Unlike LZMA1
// properties it does not carry a dictionary size, and lc + lp is limited to 4.
fn lzma2_props(prop u8, dict_size int) !Properties {
	b := int(prop)
	if b >= 9 * 5 * 5 {
		return error('invalid lzma2 stream: invalid properties byte ${b}')
	}
	lc := b % 9
	rest := b / 9
	lp := rest % 5
	pb := rest / 5
	if lc + lp > lzma2_lclp_max {
		return error('invalid lzma2 stream: lc + lp must not exceed 4')
	}
	return Properties{
		lc:        lc
		lp:        lp
		pb:        pb
		dict_size: dict_size
	}
}

// decode_lzma2_ex decodes an LZMA2 chunk stream and reports the consumed input
// size, so a container can locate what follows the compressed data.
fn decode_lzma2_ex(input []u8, dict_size int, memlimit u64) !Lzma2Result {
	dict := lzma2_dict_size(dict_size)!
	if u64(dict) > memlimit {
		return error('lzma: dictionary exceeds memlimit')
	}
	output_limit := memlimit - u64(dict)
	mut pos := 0
	mut out := []u8{}
	mut props := Properties{
		dict_size: dict
	}
	// The LZMA1 decoder keeps the LZMA2 dictionary as its history, so one
	// instance spans chunks until a dictionary reset. It is created lazily:
	// streams made only of uncompressed chunks never need LZMA1.
	mut decoder := &Lzma1Decoder(unsafe { nil })
	mut copied := 0 // bytes of decoder.output() already appended to out
	mut history_start := 0 // start in out of the data since the last dictionary reset
	mut need_init := u8(0xE0) // like the LZMA SDK's needInitLevel
	for {
		if pos >= input.len {
			return error('invalid lzma2 stream: truncated before the end marker')
		}
		control := input[pos]
		pos++
		if control == 0 {
			break
		}
		if control & 0x80 == 0 {
			// Uncompressed chunk: two-byte big-endian size minus one, then data.
			if control == 0x01 {
				// Dictionary reset.
				need_init = 0xC0
				decoder = &Lzma1Decoder(unsafe { nil })
				copied = 0
				history_start = out.len
			} else if control > 2 || need_init == 0xE0 {
				return error('invalid lzma2 stream: unexpected control byte 0x${control:02x}')
			}
			if pos + 2 > input.len {
				return error('invalid lzma2 stream: truncated uncompressed chunk header')
			}
			size := (int(input[pos]) << 8 | int(input[pos + 1])) + 1
			pos += 2
			if size > lzma2_max_raw {
				return error('invalid lzma2 stream: uncompressed chunk is too big')
			}
			if size > input.len - pos {
				return error('invalid lzma2 stream: truncated uncompressed chunk')
			}
			check_output_growth(out.len, size, output_limit)!
			raw := input[pos..pos + size]
			pos += size
			if isnil(decoder) {
				out << raw
			} else {
				// Uncompressed data extends the dictionary exactly like
				// decoded bytes: Lzma1Decoder keeps its history in `out`, so
				// appending there lets later LZMA chunks reference it.
				decoder.out << raw
				decoded := decoder.output()
				out << decoded[copied..]
				copied = decoded.len
			}
			continue
		}

		// LZMA chunk.
		if control < need_init {
			return error('invalid lzma2 stream: unexpected control byte 0x${control:02x}')
		}
		need_init = 0
		if pos + 4 > input.len {
			return error('invalid lzma2 stream: truncated LZMA chunk header')
		}
		unpack_size := ((int(control & 0x1f) << 16) | (int(input[pos]) << 8 | int(input[pos + 1]))) + 1
		pack_size := (int(input[pos + 2]) << 8 | int(input[pos + 3])) + 1
		pos += 4
		if unpack_size > lzma2_max_uncompressed {
			return error('invalid lzma2 stream: LZMA chunk unpack size ${unpack_size} exceeds 2 MiB')
		}
		if pack_size > lzma2_max_compressed {
			return error('invalid lzma2 stream: LZMA chunk pack size ${pack_size} exceeds 64 KiB')
		}
		mut reset_dict := false
		mut reset_props := false
		if control >= 0xc0 {
			if pos >= input.len {
				return error('invalid lzma2 stream: truncated LZMA chunk properties')
			}
			props = lzma2_props(input[pos], dict)!
			pos++
			reset_props = true
			if control >= 0xe0 {
				reset_dict = true
			}
		}
		if pack_size > input.len - pos {
			return error('invalid lzma2 stream: truncated LZMA chunk data')
		}
		check_output_growth(out.len, unpack_size, output_limit)!
		payload := input[pos..pos + pack_size]
		pos += pack_size
		if reset_dict {
			decoder = &Lzma1Decoder(unsafe { nil })
			copied = 0
			history_start = out.len
		}
		if isnil(decoder) {
			// The decoder counts preset bytes in its own output. Deduct only
			// the earlier bytes, which are unavailable as match history.
			start := if out.len - history_start > dict { out.len - dict } else { history_start }
			decoder = new_lzma1_decoder(props, out[start..], memlimit - u64(start))!
			copied = out.len - start
		} else if reset_props {
			decoder.reset_props(props)!
		} else if control >= 0xa0 {
			decoder.reset_state()
		}
		decoder.decode_chunk(payload, i64(unpack_size), false)!
		decoded := decoder.output()
		if decoded.len != copied + unpack_size {
			return error('invalid lzma2 stream: LZMA chunk decoded ${decoded.len - copied} bytes, expected ${unpack_size}')
		}
		out << decoded[copied..]
		copied = decoded.len
	}
	return Lzma2Result{
		out:      out
		consumed: pos
	}
}
