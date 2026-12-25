// PNG chunk parsing and PNG Third Edition metadata exposure.
module png

import encoding.binary
import hash.crc32

// max_chunk_size caps non-IDAT ancillary chunk payloads (16 MiB, as in PNG-3 tools).
const max_chunk_size = 16 * 1024 * 1024
// max_idat_size caps the concatenated IDAT payload (128 MiB).
const max_idat_size = 128 * 1024 * 1024
// max_dimensions caps the total pixel count before allocating decode buffers.
const max_dimensions = 64_000_000

// Chunk is a single PNG chunk with its validated four-letter type and payload.
pub struct Chunk {
pub:
	kind string
	data []u8
}

// Header holds the fields of a validated PNG IHDR chunk.
pub struct Header {
pub:
	width         int
	height        int
	bit_depth     u8
	color_type    u8
	compression   u8
	filter_method u8
	interlace     u8
}

// CICP holds the four bytes of a PNG Third Edition cICP chunk (ITU-T H.273).
pub struct CICP {
pub:
	color_primaries          u8
	transfer_characteristics u8
	matrix_coefficients      u8
	video_full_range_flag    u8
}

// MDCV holds the raw fields of a PNG Third Edition mDCV chunk
// (SMPTE ST 2086 mastering display color volume, chromaticities in 1/50000).
pub struct MDCV {
pub:
	r_x           u16
	r_y           u16
	g_x           u16
	g_y           u16
	b_x           u16
	b_y           u16
	w_x           u16
	w_y           u16
	max_luminance u32
	min_luminance u32
}

// CLLI holds the raw fields of a PNG Third Edition cLLI chunk
// (SMPTE ST 2086 content light level, luminance in cd/m^2).
pub struct CLLI {
pub:
	max_content_light_level       u32
	max_frame_average_light_level u32
}

// Metadata carries the decoded PNG-3 color/ancillary chunks and stream statistics.
pub struct Metadata {
pub mut:
	header               Header
	cicp                 ?CICP
	mdcv                 ?MDCV
	clli                 ?CLLI
	exif                 []u8
	idot                 []u8
	chunks               []Chunk
	pre_idat_chunk_count int
	idat_chunk_count     int
	idat_size            int
}

// ParseResult holds a validated PNG chunk stream plus the concatenated IDAT payload.
pub struct ParseResult {
pub:
	header   Header
	metadata Metadata
	chunks   []Chunk
	idat     []u8
	ihdr     []u8
}

struct ChunkParser {
mut:
	data       []u8
	pos        int
	index      int
	seen       map[string]bool
	header     Header
	ihdr       []u8
	plte_len   int
	chunks     []Chunk
	metadata   Metadata
	idat       []u8
	idat_count int
	idat_ended bool
	iend       bool
}

// parse_chunks validates the PNG signature, CRCs, chunk ordering and PNG-3 chunk
// payload rules, and returns the parsed metadata and concatenated IDAT stream.
pub fn parse_chunks(data []u8) !ParseResult {
	if data.len < signature.len || data[..signature.len].bytestr() != signature {
		return error('image: invalid PNG signature')
	}
	mut p := ChunkParser{
		data: data
		pos:  signature.len
		seen: map[string]bool{}
	}
	p.parse_all()!
	p.metadata.header = p.header
	p.metadata.idat_size = p.idat.len
	p.metadata.chunks = p.chunks
	return ParseResult{
		header:   p.header
		metadata: p.metadata
		chunks:   p.chunks
		idat:     p.idat
		ihdr:     p.ihdr
	}
}

fn (mut p ChunkParser) parse_all() ! {
	for p.pos < p.data.len {
		if p.iend {
			return error('png: data after IEND')
		}
		remaining := p.data.len - p.pos
		if remaining < 12 {
			return error('png: truncated PNG chunk')
		}
		length := binary.big_endian_u32_at(p.data, p.pos)
		if length > u32(max_int - 12) {
			return error('png: PNG chunk too large')
		}
		kind := p.data[p.pos + 4..p.pos + 8].bytestr()
		if !valid_chunk_type(kind) {
			return error('png: invalid PNG chunk type')
		}
		mut limit := u32(max_chunk_size)
		if kind == 'IDAT' {
			limit = u32(max_idat_size)
		}
		if length > limit {
			return error('png: PNG chunk too large')
		}
		end := p.pos + 12 + int(length)
		if end > p.data.len {
			return error('png: truncated PNG chunk data')
		}
		want_crc := binary.big_endian_u32_at(p.data, p.pos + 8 + int(length))
		got_crc := crc32.sum(p.data[p.pos + 4..p.pos + 8 + int(length)])
		if want_crc != got_crc {
			// Critical chunks must have valid CRCs; a corrupt ancillary chunk is
			// skipped so that recoverable images remain readable.
			if is_critical(kind) {
				return error('png: chunk CRC mismatch')
			}
			p.pos = end
			p.index++
			continue
		}
		// Borrow the validated payload directly from the input buffer.
		payload := unsafe { p.data[p.pos + 8..p.pos + 8 + int(length)] }
		p.pos = end

		if kind == 'CgBI' {
			return error('image: Apple CgBI PNG is not supported')
		}
		p.handle_chunk(kind, payload)!
		p.index++
	}
	if !p.iend {
		return error('png: missing IEND chunk')
	}
}

fn valid_chunk_type(kind string) bool {
	if kind.len != 4 {
		return false
	}
	kb := kind.bytes()
	for i in 0 .. 4 {
		b := kb[i]
		if b < u8(65) || (b > u8(90) && (b < u8(97) || b > u8(122))) {
			return false
		}
	}
	// The third letter is reserved and must be uppercase; critical chunks
	// cannot be safe-to-copy (fourth letter lowercase).
	if kb[2] < u8(65) || kb[2] > u8(90) {
		return false
	}
	if kb[0] >= u8(65) && kb[0] <= u8(90) && kb[3] >= u8(97) && kb[3] <= u8(122) {
		return false
	}
	return true
}

fn is_critical(kind string) bool {
	b := kind.bytes()[0]
	return b >= u8(65) && b <= u8(90)
}

fn is_repeatable(kind string) bool {
	return kind == 'IDAT' || kind == 'sPLT' || kind == 'dSIG' || kind == 'iDOT'
}

fn (mut p ChunkParser) handle_chunk(kind string, data []u8) ! {
	// IHDR must be the first chunk and may occur only once.
	if p.index == 0 && kind != 'IHDR' {
		return error('png: IHDR must be the first chunk')
	}
	if p.seen[kind] && !is_repeatable(kind) {
		return error('png: duplicate PNG chunk ${kind}')
	}

	if is_critical(kind) && kind != 'IHDR' && kind != 'PLTE' && kind != 'IDAT' && kind != 'IEND' {
		return error('png: unknown critical PNG chunk ${kind}')
	}

	// Enforce the PNG-3 ordering rules for tracked chunks.
	p.check_order(kind)!

	match kind {
		'IHDR' {
			p.parse_ihdr(data)!
		}
		'PLTE' {
			p.parse_plte(data)!
		}
		'IDAT' {
			if p.idat_ended {
				return error('png: IDAT chunks must be contiguous')
			}
			if p.idat.len > max_idat_size - data.len {
				return error('png: IDAT chunk too large')
			}
			p.idat << data
			p.idat_count++
			if !p.seen['IDAT'] {
				p.metadata.pre_idat_chunk_count = p.chunks.len
			}
		}
		'IEND' {
			if data.len != 0 {
				return error('png: IEND must be empty')
			}
			if p.idat_count == 0 {
				return error('png: missing IDAT chunk')
			}
			p.iend = true
		}
		'cICP' {
			cicp := parse_cicp(data)!
			p.metadata.cicp = cicp
		}
		'mDCV' {
			p.metadata.mdcv = parse_mdcv(data)!
		}
		'cLLI' {
			p.metadata.clli = parse_clli(data)!
		}
		'eXIf' {
			if !valid_exif(data) {
				return error('png: invalid eXIf chunk')
			}
			p.metadata.exif = data
		}
		'iDOT' {
			// Apple's iDOT is an ordinary ancillary chunk; keep its raw payload.
			if p.metadata.idot.len == 0 {
				p.metadata.idot = data
			}
		}
		else {
			p.validate_ancillary_payload(kind, data)!
		}
	}

	if kind != 'IHDR' && kind != 'IDAT' && kind != 'IEND' {
		p.chunks << Chunk{ kind: kind, data: data }
	}
	p.seen[kind] = true
	if kind == 'IDAT' {
		p.idat_ended = true
		p.metadata.idat_chunk_count = p.idat_count
	}
}

fn (p ChunkParser) check_order(kind string) ! {
	idat := p.seen['IDAT']
	plte := p.seen['PLTE']
	paletted := p.header.color_type == 3

	// These must precede PLTE and IDAT.
	if kind in ['cHRM', 'cICP', 'gAMA', 'iCCP', 'mDCV', 'cLLI', 'sBIT', 'sRGB'] {
		if plte || idat {
			return error('png: ${kind} chunk out of order')
		}
	}
	// These must precede IDAT.
	if kind in ['bKGD', 'hIST', 'tRNS', 'pHYs', 'sPLT', 'acTL', 'eXIf'] {
		if idat {
			return error('png: ${kind} chunk out of order')
		}
		if paletted && kind in ['bKGD', 'hIST', 'tRNS'] && !plte {
			return error('png: ${kind} chunk must follow PLTE')
		}
	}
	if kind == 'PLTE' {
		if idat || p.header.color_type == 0 || p.header.color_type == 4 {
			return error('png: PLTE chunk out of order')
		}
		if p.seen['tRNS'] || p.seen['bKGD'] || p.seen['hIST'] {
			return error('png: PLTE chunk out of order')
		}
	}
	if kind == 'IDAT' {
		if paletted && !plte {
			return error('png: missing PLTE chunk')
		}
		// PNG-3: mDCV requires cICP; sRGB and iCCP cannot both be present.
		if p.seen['mDCV'] && !p.seen['cICP'] {
			return error('png: mDCV requires cICP')
		}
		if p.seen['sRGB'] && p.seen['iCCP'] {
			return error('png: sRGB and iCCP conflict')
		}
	}
	return
}

fn (mut p ChunkParser) parse_ihdr(data []u8) ! {
	if data.len != 13 {
		return error('png: invalid IHDR length')
	}
	w := int(binary.big_endian_u32_at(data, 0))
	h := int(binary.big_endian_u32_at(data, 4))
	if w <= 0 || h <= 0 || w > max_i32 || h > max_i32 {
		return error('image: invalid or oversized image dimensions')
	}
	if u64(w) * u64(h) > max_dimensions {
		return error('image: invalid or oversized image dimensions')
	}
	bit_depth := data[8]
	color_type := data[9]
	valid_depth := match color_type {
		0 { bit_depth in [u8(1), 2, 4, 8, 16] }
		3 { bit_depth in [u8(1), 2, 4, 8] }
		2, 4, 6 { bit_depth in [u8(8), 16] }
		else { false }
	}
	if !valid_depth {
		return error('png: invalid color type / bit depth combination')
	}
	if data[10] != 0 || data[11] != 0 || data[12] > 1 {
		return error('png: unsupported IHDR compression, filter, or interlace method')
	}
	p.ihdr = data
	p.header = Header{
		width:         w
		height:        h
		bit_depth:     bit_depth
		color_type:    color_type
		compression:   data[10]
		filter_method: data[11]
		interlace:     data[12]
	}
}

fn (mut p ChunkParser) parse_plte(data []u8) ! {
	if data.len < 3 || data.len > 768 || data.len % 3 != 0 {
		return error('png: invalid PLTE length')
	}
	entries := data.len / 3
	if p.header.color_type == 3 && entries > (1 << p.header.bit_depth) {
		return error('png: PLTE exceeds image bit depth')
	}
	p.plte_len = entries
}

fn parse_cicp(data []u8) !CICP {
	if data.len != 4 || data[2] != 0 || data[3] > 1 {
		return error('png: invalid cICP chunk')
	}
	return CICP{
		color_primaries:          data[0]
		transfer_characteristics: data[1]
		matrix_coefficients:      data[2]
		video_full_range_flag:    data[3]
	}
}

fn parse_mdcv(data []u8) !MDCV {
	if data.len != 24 || !are_png_u32s(data[16..24]) {
		return error('png: invalid mDCV chunk')
	}
	mut chroma := []u16{len: 8}
	for i in 0 .. 8 {
		v := binary.big_endian_u16_at(data, i * 2)
		if v > 50000 {
			return error('png: invalid mDCV chromaticity')
		}
		chroma[i] = v
	}
	return MDCV{
		r_x:           chroma[0]
		r_y:           chroma[1]
		g_x:           chroma[2]
		g_y:           chroma[3]
		b_x:           chroma[4]
		b_y:           chroma[5]
		w_x:           chroma[6]
		w_y:           chroma[7]
		max_luminance: binary.big_endian_u32_at(data, 16)
		min_luminance: binary.big_endian_u32_at(data, 20)
	}
}

fn parse_clli(data []u8) !CLLI {
	if data.len != 8 || !are_png_u32s(data) {
		return error('png: invalid cLLI chunk')
	}
	return CLLI{
		max_content_light_level:       binary.big_endian_u32_at(data, 0)
		max_frame_average_light_level: binary.big_endian_u32_at(data, 4)
	}
}

fn valid_exif(data []u8) bool {
	if data.len < 4 {
		return false
	}
	head := data[..4].bytestr()
	return head == 'MM\x00\x2a' || head == 'II\x2a\x00'
}

fn are_png_u32s(data []u8) bool {
	for i := 0; i + 4 <= data.len; i += 4 {
		if data[i] & 0x80 != 0 {
			return false
		}
	}
	return true
}

fn (p ChunkParser) validate_ancillary_payload(kind string, data []u8) ! {
	channels := match p.header.color_type {
		0 { 1 }
		2 { 3 }
		3 { 1 }
		4 { 2 }
		6 { 4 }
		else { 0 }
	}
	sample_size := if channels <= 2 { 2 } else { 6 }
	paletted := p.header.color_type == 3
	match kind {
		'gAMA' {
			if data.len != 4 || !are_png_u32s(data) || binary.big_endian_u32_at(data, 0) == 0 {
				return error('png: invalid gAMA chunk')
			}
		}
		'cHRM' {
			if data.len != 32 || !are_png_u32s(data) {
				return error('png: invalid cHRM chunk')
			}
		}
		'sRGB' {
			if data.len != 1 || data[0] > 3 {
				return error('png: invalid sRGB chunk')
			}
		}
		'pHYs' {
			if data.len != 9 || data[0] & 0x80 != 0 || data[4] & 0x80 != 0 || data[8] > 1 {
				return error('png: invalid pHYs chunk')
			}
		}
		'tIME' {
			if data.len != 7 || data[1] < 1 || data[1] > 12 || data[2] < 1 || data[2] > 31
				|| data[3] > 23 || data[4] > 59 || data[5] > 60 {
				return error('png: invalid tIME chunk')
			}
		}
		'sBIT' {
			want := if paletted { 3 } else { channels }
			if data.len != want {
				return error('png: invalid sBIT length')
			}
			limit := if paletted { 8 } else { int(p.header.bit_depth) }
			for b in data {
				if b == 0 || int(b) > limit {
					return error('png: invalid sBIT chunk')
				}
			}
		}
		'tRNS' {
			if data.len > 256 {
				return error('png: invalid tRNS length')
			}
			if paletted {
				if data.len > p.plte_len {
					return error('png: tRNS exceeds PLTE entries')
				}
			} else if p.header.color_type == 0 || p.header.color_type == 2 {
				if data.len != sample_size {
					return error('png: invalid tRNS length')
				}
			} else {
				return error('png: tRNS not allowed for this color type')
			}
		}
		'bKGD' {
			if paletted {
				if data.len != 1 || p.plte_len == 0 || int(data[0]) >= p.plte_len {
					return error('png: invalid bKGD chunk')
				}
			} else if data.len != sample_size {
				return error('png: invalid bKGD length')
			}
		}
		'hIST' {
			if data.len != p.plte_len * 2 {
				return error('png: invalid hIST length')
			}
		}
		'iCCP' {
			name, rest, ok := split_keyword(data)
			if !ok || name.len == 0 || rest.len < 2 || rest[0] != 0 {
				return error('png: invalid iCCP chunk')
			}
		}
		'zTXt' {
			name, rest, ok := split_keyword(data)
			if !ok || name.len == 0 || rest.len < 2 || rest[0] != 0 {
				return error('png: invalid zTXt chunk')
			}
		}
		'tEXt' {
			name, _, ok := split_keyword(data)
			if !ok || name.len == 0 {
				return error('png: invalid tEXt chunk')
			}
		}
		'iTXt' {
			name, rest, ok := split_keyword(data)
			if !ok || name.len == 0 || rest.len < 2 || rest[0] > 1 || rest[1] != 0 {
				return error('png: invalid iTXt chunk')
			}
		}
		'sPLT' {
			name, rest, ok := split_keyword(data)
			if !ok || name.len == 0 || rest.len < 1 || (rest[0] != 8 && rest[0] != 16) {
				return error('png: invalid sPLT chunk')
			}
			entry_size := if rest[0] == 8 { 6 } else { 10 }
			entries := rest[1..]
			if entries.len % entry_size != 0 {
				return error('png: invalid sPLT length')
			}
		}
		else {}
	}
	return
}

fn split_keyword(data []u8) (string, []u8, bool) {
	for i, b in data {
		if b == 0 {
			kw := data[..i].bytestr()
			if kw.len == 0 || kw.len > 79 {
				return '', []u8{}, false
			}
			for c in kw.bytes() {
				if c < 0x20 || (c > 0x7e && c < 0xa1) {
					return '', []u8{}, false
				}
			}
			return kw, data[i + 1..], true
		}
	}
	return '', []u8{}, false
}

// make_chunk builds a length-prefixed, CRC-terminated PNG chunk.
pub fn make_chunk(kind string, payload []u8) []u8 {
	mut out := []u8{len: 12 + payload.len}
	n := u32(payload.len)
	out[0] = u8(n >> 24)
	out[1] = u8(n >> 16)
	out[2] = u8(n >> 8)
	out[3] = u8(n)
	for i in 0 .. 4 {
		out[4 + i] = kind[i]
	}
	for i in 0 .. payload.len {
		out[8 + i] = payload[i]
	}
	crc := crc32.sum(out[4..8 + payload.len])
	out[8 + payload.len] = u8(crc >> 24)
	out[9 + payload.len] = u8(crc >> 16)
	out[10 + payload.len] = u8(crc >> 8)
	out[11 + payload.len] = u8(crc)
	return out
}

pub fn (c CICP) to_bytes() []u8 {
	return [u8(c.color_primaries), c.transfer_characteristics, c.matrix_coefficients,
		c.video_full_range_flag]
}

pub fn (m MDCV) to_bytes() []u8 {
	mut out := []u8{len: 24}
	chroma := [m.r_x, m.r_y, m.g_x, m.g_y, m.b_x, m.b_y, m.w_x, m.w_y]
	for i, v in chroma {
		out[i * 2] = u8(v >> 8)
		out[i * 2 + 1] = u8(v)
	}
	write_be32(mut out, 16, m.max_luminance)
	write_be32(mut out, 20, m.min_luminance)
	return out
}

pub fn (c CLLI) to_bytes() []u8 {
	mut out := []u8{len: 8}
	write_be32(mut out, 0, c.max_content_light_level)
	write_be32(mut out, 4, c.max_frame_average_light_level)
	return out
}

pub fn (h Header) to_bytes() []u8 {
	mut out := []u8{len: 13}
	write_be32(mut out, 0, u32(h.width))
	write_be32(mut out, 4, u32(h.height))
	out[8] = h.bit_depth
	out[9] = h.color_type
	out[10] = h.compression
	out[11] = h.filter_method
	out[12] = h.interlace
	return out
}

fn write_be32(mut buf []u8, at int, v u32) {
	buf[at] = u8(v >> 24)
	buf[at + 1] = u8(v >> 16)
	buf[at + 2] = u8(v >> 8)
	buf[at + 3] = u8(v)
}
