module png

import compress.zlib
import encoding.binary
import image
import image.color

struct TestWriter {
mut:
	bytes []u8
}

fn (mut w TestWriter) write(data []u8) !int {
	// Exercise partial writes.
	n := if data.len > 3 { 3 } else { data.len }
	w.bytes << data[..n]
	return n
}

fn sample_cicp() CICP {
	return CICP{
		color_primaries:          9
		transfer_characteristics: 16
		matrix_coefficients:      0
		video_full_range_flag:    1
	}
}

fn sample_mdcv() MDCV {
	return MDCV{
		r_x:           34000
		r_y:           16000
		g_x:           13250
		g_y:           34500
		b_x:           7500
		b_y:           3000
		w_x:           15635
		w_y:           16450
		max_luminance: 10000000
		min_luminance: 50
	}
}

fn sample_clli() CLLI {
	return CLLI{
		max_content_light_level:       5000000
		max_frame_average_light_level: 2000000
	}
}

fn sample_exif() []u8 {
	return [u8(0x49), 0x49, 42, 0, 8, 0, 0, 0]
}

fn build_png(header Header, pre []Chunk, idat []u8, post []Chunk) []u8 {
	mut out := []u8{}
	out << signature.bytes()
	out << make_chunk('IHDR', header.to_bytes())
	for c in pre {
		out << make_chunk(c.kind, c.data)
	}
	if idat.len > 0 {
		out << make_chunk('IDAT', idat)
	}
	for c in post {
		out << make_chunk(c.kind, c.data)
	}
	out << make_chunk('IEND', []u8{})
	return out
}

fn rgba_header(w int, h int) Header {
	return Header{
		width:         w
		height:        h
		bit_depth:     8
		color_type:    6
		compression:   0
		filter_method: 0
		interlace:     0
	}
}

fn chunk_kinds(data []u8) []string {
	mut kinds := []string{}
	mut pos := signature.len
	for pos + 12 <= data.len {
		n := int(binary.big_endian_u32_at(data, pos))
		if pos + 12 + n > data.len {
			break
		}
		kinds << data[pos + 4..pos + 8].bytestr()
		pos += 12 + n
	}
	return kinds
}

fn expect_decode_error(name string, data []u8) ! {
	if _ := decode_bytes_with_metadata(data) {
		return error('${name}: expected decode to fail')
	}
}

fn expect_png_error(name string, data []u8) ! {
	expect_decode_error(name, data)!
	if _, _ := decode_config_bytes_with_metadata(data) {
		return error('${name}: expected decode_config to fail')
	}
}

fn test_decode_exposes_png3_metadata() ! {
	raw := [u8(0), 255, 0, 0, 255, 0, 255, 0, 255]
	compressed := zlib.compress(raw)!
	idot := []u8{len: 28}
	pre := [
		Chunk{ kind: 'cICP', data: sample_cicp().to_bytes() },
		Chunk{ kind: 'mDCV', data: sample_mdcv().to_bytes() },
		Chunk{ kind: 'cLLI', data: sample_clli().to_bytes() },
		Chunk{ kind: 'eXIf', data: sample_exif() },
		Chunk{ kind: 'abCd', data: [u8(1), 2, 3] },
	]
	post := [Chunk{ kind: 'iDOT', data: idot }]
	data := build_png(rgba_header(2, 1), pre, compressed, post)

	img := decode_bytes_with_metadata(data)!
	assert img.bounds() == image.rect(0, 0, 2, 1)
	assert color.to_nrgba(img.at(0, 0)) == color.NRGBA{255, 0, 0, 255}
	assert color.to_nrgba(img.at(1, 0)) == color.NRGBA{0, 255, 0, 255}
	assert img.metadata.cicp? == sample_cicp()
	assert img.metadata.mdcv? == sample_mdcv()
	assert img.metadata.clli? == sample_clli()
	assert img.metadata.exif == sample_exif()
	assert img.metadata.idot == idot
	assert img.metadata.header.width == 2
	assert img.metadata.header.bit_depth == 8
	assert img.metadata.header.color_type == 6
	assert img.metadata.pre_idat_chunk_count == 5
	assert img.metadata.idat_chunk_count == 1
	assert img.metadata.idat_size == compressed.len
	assert img.metadata.chunks.len == 6

	cfg, meta := decode_config_bytes_with_metadata(data)!
	assert cfg.width == 2 && cfg.height == 1
	assert cfg.color_model == color.nrgba_model
	assert meta.cicp? == sample_cicp()
	assert meta.idot == idot

	plain := decode_bytes(data)!
	assert color.to_nrgba(plain.at(1, 0)) == color.NRGBA{0, 255, 0, 255}
	plain_cfg := decode_config_bytes(data)!
	assert plain_cfg.width == 2
}

fn test_decode_enforces_png3_chunk_order() ! {
	raw := [u8(0), 10, 20, 30, 255]
	compressed := zlib.compress(raw)!
	cicp := Chunk{ kind: 'cICP', data: sample_cicp().to_bytes() }
	mdcv := Chunk{ kind: 'mDCV', data: sample_mdcv().to_bytes() }
	clli := Chunk{ kind: 'cLLI', data: sample_clli().to_bytes() }
	exif := Chunk{ kind: 'eXIf', data: sample_exif() }

	for c in [cicp, mdcv, clli, exif] {
		data := build_png(rgba_header(1, 1), [cicp, mdcv], compressed, [c])
		expect_png_error('${c.kind} after IDAT', data)!
	}

	// Duplicate unique ancillary chunks.
	for c in [cicp, exif] {
		data := build_png(rgba_header(1, 1), [c, c], compressed, [])
		expect_png_error('duplicate ${c.kind}', data)!
	}

	// mDCV cannot appear without cICP.
	expect_png_error('mDCV without cICP', build_png(rgba_header(1, 1), [mdcv], compressed, []))!

	// cICP/mDCV/cLLI must precede PLTE.
	pal_header := Header{
		width:         1
		height:        1
		bit_depth:     8
		color_type:    3
		compression:   0
		filter_method: 0
		interlace:     0
	}
	plte := Chunk{ kind: 'PLTE', data: [u8(10), 20, 30] }
	expect_png_error('cICP after PLTE', build_png(pal_header, [plte, cicp],
		zlib.compress([u8(0), 0])!, []))!

	// sRGB and iCCP are mutually exclusive.
	srgb := Chunk{ kind: 'sRGB', data: [u8(0)] }
	iccp := Chunk{ kind: 'iCCP', data: [u8(0x70), 0, 0] }
	expect_png_error('sRGB with iCCP', build_png(rgba_header(1, 1), [srgb, iccp], compressed, []))!
}

fn test_decode_rejects_invalid_chunk_payloads() ! {
	compressed := zlib.compress([u8(0), 10, 20, 30, 255])!
	mut bad := [
		Chunk{ kind: 'cICP', data: [u8(9), 16, 0] },
		Chunk{ kind: 'cICP', data: [u8(9), 16, 1, 1] },
		Chunk{ kind: 'cICP', data: [u8(9), 16, 0, 2] },
		Chunk{ kind: 'mDCV', data: []u8{len: 23} },
		Chunk{ kind: 'mDCV', data: []u8{len: 24} },
		Chunk{ kind: 'cLLI', data: []u8{len: 7} },
		Chunk{ kind: 'cLLI', data: [u8(0x80), 0, 0, 0, 0, 0, 0, 1] },
		Chunk{ kind: 'eXIf', data: [u8(1), 2, 3] },
		Chunk{ kind: 'gAMA', data: [u8(0), 0, 0, 0] },
		Chunk{ kind: 'sRGB', data: [u8(4)] },
		Chunk{ kind: 'pHYs', data: [u8(0x80), 0, 0, 0, 0, 0, 0, 1, 1] },
	]
	// Give mDCV a high-bit luminance to exercise PNG u32 validation.
	mut bad_mdcv := []u8{len: 24}
	bad_mdcv[16] = 0x80
	bad[4] = Chunk{ kind: 'mDCV', data: bad_mdcv }

	for i, c in bad {
		expect_png_error('invalid ${c.kind} case ${i}', build_png(rgba_header(1, 1), [c], compressed, []))!
	}

	// Corrupt a CRC byte.
	mut corrupted := build_png(rgba_header(1, 1), [Chunk{ kind: 'cICP', data: sample_cicp().to_bytes() }],
		compressed, [])
	corrupted[corrupted.len - 1] ^= 0xff
	expect_png_error('bad CRC', corrupted)!

	// Unknown critical chunk and duplicate critical chunks.
	expect_png_error('unknown critical', build_png(rgba_header(1, 1),
		[Chunk{ kind: 'ABCD', data: [u8(1)] }], compressed, []))!

	mut dup_ihdr := []u8{}
	dup_ihdr << signature.bytes()
	dup_ihdr << make_chunk('IHDR', rgba_header(1, 1).to_bytes())
	dup_ihdr << make_chunk('IHDR', rgba_header(1, 1).to_bytes())
	dup_ihdr << make_chunk('IDAT', compressed)
	dup_ihdr << make_chunk('IEND', []u8{})
	expect_png_error('duplicate IHDR chunk', dup_ihdr)!

	// Non-contiguous IDAT.
	mut split := []u8{}
	split << signature.bytes()
	split << make_chunk('IHDR', rgba_header(1, 1).to_bytes())
	split << make_chunk('IDAT', compressed[..3])
	split << make_chunk('tEXt', [u8(0x6b), 0, 0x76])
	split << make_chunk('IDAT', compressed[3..])
	split << make_chunk('IEND', []u8{})
	expect_png_error('non-contiguous IDAT', split)!

	// IEND with payload and trailing data after IEND.
	mut iend_data := build_png(rgba_header(1, 1), [], compressed, [])
	iend_data << make_chunk('IEND', [u8(1)])
	expect_png_error('IEND with data', iend_data)!
	mut trailing := build_png(rgba_header(1, 1), [], compressed, [])
	trailing << make_chunk('tEXt', [u8(0x6b), 0, 0x76])
	expect_png_error('data after IEND', trailing)!
}

fn test_decode_rejects_overflow_and_short_scanlines() ! {
	// width * height overflow and oversized allocations.
	for dims in [[0x7fffffff, 0x7fffffff], [0x40000000, 4], [0x10000000, 1]] {
		h := rgba_header(dims[0], dims[1])
		data := build_png(h, [], [u8(0x78), 0x9c, 0x03, 0x00, 0x00, 0x00, 0x00, 0x01], [])
		expect_png_error('oversized dimensions', data)!
	}

	// Valid zlib stream with too few scanline bytes.
	expect_decode_error('short scanline', build_png(rgba_header(2, 1), [],
		zlib.compress([u8(0), 1, 2, 3])!, []))!
	// Empty zlib stream.
	expect_decode_error('empty IDAT', build_png(rgba_header(1, 1), [], zlib.compress([]u8{})!, []))!
	// Invalid scanline filter type.
	expect_decode_error('bad filter byte', build_png(rgba_header(1, 1), [],
		zlib.compress([u8(9), 1, 2, 3, 4])!, []))!
	// Truncated IDAT zlib payload.
	expect_decode_error('truncated zlib', build_png(rgba_header(1, 1), [],
		[u8(0x78), 0x9c, 0x01], []))!
	// Missing IEND.
	mut no_iend := []u8{}
	no_iend << signature.bytes()
	no_iend << make_chunk('IHDR', rgba_header(1, 1).to_bytes())
	no_iend << make_chunk('IDAT', zlib.compress([u8(0), 1, 2, 3, 4])!)
	expect_png_error('missing IEND', no_iend)!
}

fn test_save_with_options_palette_roundtrip() ! {
	mut src := image.new_nrgba(image.rect(0, 0, 3, 2))
	src.set_nrgba(0, 0, color.NRGBA{255, 0, 0, 255})
	src.set_nrgba(1, 0, color.NRGBA{0, 255, 0, 128})
	src.set_nrgba(2, 0, color.NRGBA{0, 0, 255, 255})
	src.set_nrgba(0, 1, color.NRGBA{0, 0, 255, 255})
	src.set_nrgba(1, 1, color.NRGBA{255, 0, 0, 255})
	src.set_nrgba(2, 1, color.NRGBA{0, 255, 0, 128})

	palette := [
		color.NRGBA{255, 0, 0, 255},
		color.NRGBA{0, 255, 0, 128},
		color.NRGBA{0, 0, 255, 255},
	]
	idot := []u8{len: 28, init: u8(7)}
	opts := SaveOptions{
		palette:           palette
		compression_level: 9
		cicp:              sample_cicp()
		mdcv:              sample_mdcv()
		clli:              sample_clli()
		exif:              sample_exif()
		idot:              idot
	}
	data := encode_to_bytes_with_options(src, opts)!
	assert chunk_kinds(data) == ['IHDR', 'cICP', 'mDCV', 'cLLI', 'PLTE', 'tRNS', 'eXIf', 'IDAT',
		'iDOT', 'IEND']

	decoded := decode_bytes_with_metadata(data)!
	assert decoded.bounds() == src.bounds()
	for y in 0 .. 2 {
		for x in 0 .. 3 {
			assert color.to_nrgba(decoded.at(x, y)) == src.nrgba_at(x, y)
		}
	}
	assert decoded.metadata.header.color_type == 3
	assert decoded.metadata.header.bit_depth == 2
	assert decoded.metadata.cicp? == sample_cicp()
	assert decoded.metadata.mdcv? == sample_mdcv()
	assert decoded.metadata.clli? == sample_clli()
	assert decoded.metadata.exif == sample_exif()
	assert decoded.metadata.idot == idot

	mut w := TestWriter{}
	save_with_options(mut w, src, opts)!
	assert w.bytes == data
}

fn test_save_with_options_compression_and_validation() ! {
	mut src := image.new_nrgba(image.rect(0, 0, 4, 2))
	for y in 0 .. 2 {
		for x in 0 .. 4 {
			src.set_nrgba(x, y, color.NRGBA{u8(x * 40 + y), 80, 120, 255})
		}
	}
	low := encode_to_bytes_with_options(src, compression_level: 0)!
	high := encode_to_bytes_with_options(src, compression_level: 9)!
	img_low := decode_bytes(low)!
	img_high := decode_bytes(high)!
	for y in 0 .. 2 {
		for x in 0 .. 4 {
			assert color.to_nrgba(img_low.at(x, y)) == src.nrgba_at(x, y)
			assert color.to_nrgba(img_high.at(x, y)) == src.nrgba_at(x, y)
		}
	}
	assert low.len > high.len

	// Default options match encode_to_bytes.
	assert encode_to_bytes(src)! == encode_to_bytes_with_options(src)!

	if _ := encode_to_bytes_with_options(src, compression_level: 10) {
		assert false, 'accepted invalid compression level'
	}
	if _ := encode_to_bytes_with_options(src, exif: [u8(1), 2, 3]) {
		assert false, 'accepted invalid eXIf'
	}
	if _ := encode_to_bytes_with_options(src, mdcv: sample_mdcv()) {
		assert false, 'accepted mDCV without cICP'
	}
	if _ := encode_to_bytes_with_options(src, cicp: CICP{9, 16, 1, 1}) {
		assert false, 'accepted invalid cICP'
	}
	if _ := encode_to_bytes_with_options(src, palette: []color.NRGBA{len: 257}) {
		assert false, 'accepted palette with 257 entries'
	}

	// Non-paletted image with PNG-3 metadata.
	meta_opts := SaveOptions{
		cicp: sample_cicp()
		exif: sample_exif()
	}
	with_meta := encode_to_bytes_with_options(src, meta_opts)!
	assert chunk_kinds(with_meta) == ['IHDR', 'cICP', 'eXIf', 'IDAT', 'IEND']
	decoded := decode_bytes_with_metadata(with_meta)!
	assert decoded.metadata.header.color_type == 6
	assert decoded.metadata.cicp? == sample_cicp()
	assert decoded.metadata.exif == sample_exif()
}

fn test_save_with_options_sub8_and_adam7() ! {
	// 5x3 paletted (2 colors, 1-bit indices) with Adam7 interlacing.
	palette := [color.NRGBA{20, 30, 40, 255}, color.NRGBA{200, 100, 50, 255}]
	mut src := image.new_nrgba(image.rect(0, 0, 5, 3))
	for y in 0 .. 3 {
		for x in 0 .. 5 {
			src.set_nrgba(x, y, if (x + y) % 2 == 0 { palette[0] } else { palette[1] })
		}
	}
	for filter in [FilterStrategy.none, .sub, .up, .average, .paeth, .adaptive] {
		data := encode_to_bytes_with_options(src,
			palette:   palette
			filter:    filter
			interlace: true
		)!
		decoded := decode_bytes_with_metadata(data)!
		assert decoded.metadata.header.bit_depth == 1
		assert decoded.metadata.header.interlace == 1
		for y in 0 .. 3 {
			for x in 0 .. 5 {
				assert color.to_nrgba(decoded.at(x, y)) == src.nrgba_at(x, y)
			}
		}
	}

	// 4x2 RGBA Adam7 with each filter strategy.
	mut rgba := image.new_nrgba(image.rect(0, 0, 4, 2))
	for y in 0 .. 2 {
		for x in 0 .. 4 {
			rgba.set_nrgba(x, y, color.NRGBA{u8(30 * x), u8(50 * y), 90, 255})
		}
	}
	for filter in [FilterStrategy.none, .sub, .up, .average, .paeth, .adaptive] {
		data := encode_to_bytes_with_options(rgba, filter: filter, interlace: true)!
		decoded := decode_bytes(data)!
		for y in 0 .. 2 {
			for x in 0 .. 4 {
				assert color.to_nrgba(decoded.at(x, y)) == rgba.nrgba_at(x, y)
			}
		}
	}
}

fn test_decode_sub8_gray_and_adam7() ! {
	// 8x1 1-bit grayscale: alternating white and black samples.
	h := Header{
		width:         8
		height:        1
		bit_depth:     1
		color_type:    0
		compression:   0
		filter_method: 0
		interlace:     0
	}
	data := build_png(h, [], zlib.compress([u8(0), 0b10101010])!, [])
	img := decode_bytes(data)!
	assert img.bounds() == image.rect(0, 0, 8, 1)
	for x in 0 .. 8 {
		c := color.to_nrgba(img.at(x, 0))
		want := if x % 2 == 0 { u8(255) } else { u8(0) }
		assert c.r == want && c.g == want && c.b == want && c.a == 255
	}

	// 1x1 Adam7 RGBA: only pass 7 has pixels.
	adam7_header := Header{
		width:         1
		height:        1
		bit_depth:     8
		color_type:    6
		compression:   0
		filter_method: 0
		interlace:     1
	}
	adam7_data := build_png(adam7_header, [], zlib.compress([u8(0), 12, 34, 56, 255])!, [])
	adam7_img := decode_bytes(adam7_data)!
	assert color.to_nrgba(adam7_img.at(0, 0)) == color.NRGBA{12, 34, 56, 255}
}
