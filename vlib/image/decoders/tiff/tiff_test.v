/**********************************************************************
*
* Tests for the TIFF image decoder
*
* Copyright (c) 2026 Dario Deledda. All rights reserved.
* Use of this source code is governed by an MIT license
* that can be found in the LICENSE file.
*
**********************************************************************/

module tiff

import os

fn golden_path(name string, ext string) string {
	root := @DIR
	return '${root}/testdata/${name}.${ext}'
}

fn read_golden(name string, ext string) ![]u8 {
	return os.read_bytes(golden_path(name, ext)) or {
		return error('missing ${name}.${ext}')
	}
}

fn read_meta(name string) (int, int, int) {
	txt := os.read_file(golden_path(name, 'txt')) or { return 0, 0, 0 }
	parts := txt.trim_space().split(' ')
	return parts[0].int(), parts[1].int(), parts[2].int()
}

fn cmp_rgba(got []u8, want []u8, label string) ! {
	if got.len != want.len {
		return error('${label}: len mismatch got ${got.len} want ${want.len}')
	}
	if got == want {
		return
	}
	for i in 0 .. want.len {
		if got[i] != want[i] {
			return error('${label}: byte ${i} got ${got[i]} want ${want[i]}')
		}
	}
}

fn check_golden(name string) ! {
	tif := read_golden(name, 'tif')!
	want := read_golden(name, 'rgba')!
	w, h, _ := read_meta(name)
	got := decode(tif) or {
		return error('decode failed for ${name}: ${err}')
	}
	if got.width != w || got.height != h {
		return error('${name}: size mismatch got ${got.width}x${got.height} want ${w}x${h}')
	}
	cmp_rgba(got.rgba, want, name)!
}

fn check_pages(name string) ! {
	tif := read_golden(name, 'tif')!
	_, _, npages := read_meta(name)
	anim := decode_pages(tif) or {
		return error('decode_pages failed for ${name}: ${err}')
	}
	if anim.frames.len != npages {
		return error('${name}: page count got ${anim.frames.len} want ${npages}')
	}
	for i in 0 .. npages {
		want := read_golden('${name}_page_${i:03d}', 'rgba')!
		cmp_rgba(anim.frames[i].image.rgba, want, '${name} page ${i}')!
	}
}

// ============================================================================
// Pillow fixtures: photometrics, bit depths, compressions
// ============================================================================

fn test_rgb_8_none() ! { check_golden('rgb_8_none')! }

fn test_rgb_8_packbits() ! { check_golden('rgb_8_packbits')! }

fn test_rgb_8_lzw() ! { check_golden('rgb_8_lzw')! }

fn test_gray_8_none() ! { check_golden('gray_8_none')! }

fn test_gray_8_lzw() ! { check_golden('gray_8_lzw')! }

fn test_bilevel_1_none() ! { check_golden('bilevel_1_none')! }

fn test_palette_8_none() ! { check_golden('palette_8_none')! }

fn test_gray_16_none() ! { check_golden('gray_16_none')! }

fn test_rgba_8_none() ! { check_golden('rgba_8_none')! }

// ============================================================================
// Tiled + separate-plane fixtures
// ============================================================================

fn test_tiled_chunky_none() ! { check_golden('tiled_chunky_rgb_8_none')! }

fn test_tiled_chunky_lzw() ! { check_golden('tiled_chunky_rgb_8_lzw')! }

fn test_tiled_chunky_packbits() ! { check_golden('tiled_chunky_rgb_8_packbits')! }

fn test_tiled_edge_clip() ! { check_golden('tiled_edge_clip_rgb_8_none')! }

fn test_separate_strips_none() ! { check_golden('separate_strips_rgb_8_none')! }

fn test_separate_strips_lzw() ! { check_golden('separate_strips_rgb_8_lzw')! }

fn test_separate_tiles_none() ! { check_golden('separate_tiles_rgb_8_none')! }

// ============================================================================
// Sub-byte + palette fixtures
// ============================================================================

fn test_subbyte_1_biz() ! { check_golden('subbyte_1_black_is_zero')! }

fn test_subbyte_1_wiz() ! { check_golden('subbyte_1_white_is_zero')! }

fn test_subbyte_2_biz() ! { check_golden('subbyte_2_black_is_zero')! }

fn test_subbyte_2_wiz() ! { check_golden('subbyte_2_white_is_zero')! }

fn test_subbyte_4_biz() ! { check_golden('subbyte_4_black_is_zero')! }

fn test_subbyte_4_wiz() ! { check_golden('subbyte_4_white_is_zero')! }

fn test_palette_4_none() ! { check_golden('palette_4_none')! }

// ============================================================================
// Byte order + multi-page
// ============================================================================

fn test_big_endian() ! { check_golden('big_endian_rgb_8_none')! }

fn test_multipage() ! { check_pages('multipage_2')! }

// ============================================================================
// Malformed-input tests: the decoder must return an error, not panic.
// ============================================================================

fn le16(v int) []u8 {
	return [u8(v & 0xff), u8((v >> 8) & 0xff)]
}

fn le32(v int) []u8 {
	return [u8(v & 0xff), u8((v >> 8) & 0xff), u8((v >> 16) & 0xff), u8((v >> 24) & 0xff)]
}

fn entry_short(tag int, val int) []u8 {
	mut e := le16(tag)
	e << le16(3) // SHORT
	e << le32(1)
	e << le16(val)
	e << [u8(0), 0]
	return e
}

fn build_ifd(entries [][]u8, next int) []u8 {
	mut out := le16(entries.len)
	for e in entries {
		out << e
	}
	out << le32(next)
	return out
}

fn expect_fail(name string, data []u8) ! {
	got := decode(data) or { return }
	return error('${name}: expected decode to fail, but it succeeded (${got.width}x${got.height})')
}

fn grayscale_tiff_with_entry(entry []u8) []u8 {
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(18)
	data << le16(0xffff)
	data << le32(0)
	data << le32(0) // Space for an out-of-line DOUBLE at offset 10.
	data << build_ifd([
		entry_short(tag_image_width, 1),
		entry_short(tag_image_length, 1),
		entry_short(tag_bits_per_sample, 16),
		entry_short(tag_photometric, 1),
		entry_short(tag_strip_offsets, 8),
		entry_short(tag_rows_per_strip, 1),
		entry_short(tag_strip_byte_counts, 2),
		entry,
	], 0)
	return data
}

fn test_ignores_unused_metadata_types() ! {
	for field_type in [6, 8, 11, 12] {
		mut entry := entry_short(65000, 10)
		entry[2] = u8(field_type)
		img := decode(grayscale_tiff_with_entry(entry))!
		assert img.rgba == [u8(255), 255, 255, 255]
	}
}

fn test_sample_format() ! {
	for format in [1, 4] {
		img := decode(grayscale_tiff_with_entry(entry_short(339, format)))!
		assert img.rgba == [u8(255), 255, 255, 255]
	}
	for format in [2, 3] {
		decode(grayscale_tiff_with_entry(entry_short(339, format))) or {
			assert err.msg() == 'Unsupported TIFF SampleFormat: ${format}'
			continue
		}
		assert false
	}
}

fn test_missing_bits_per_sample() ! {
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(10)
	data << [u8(0x80), 0] // One white and one black pixel, then padding.
	data << build_ifd([
		entry_short(tag_image_width, 2),
		entry_short(tag_image_length, 1),
		entry_short(tag_photometric, 1),
		entry_short(tag_strip_offsets, 8),
		entry_short(tag_rows_per_strip, 1),
		entry_short(tag_strip_byte_counts, 1),
	], 0)
	img := decode(data)!
	assert img.rgba == [u8(255), 255, 255, 255, 0, 0, 0, 255]
}

fn test_malformed_bad_byte_order() ! {
	mut data := [u8(0x00), 0x00]
	data << le16(42)
	data << le32(8)
	expect_fail('bad_byte_order', data)!
}

fn test_malformed_bad_magic() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(99)
	data << le32(8)
	expect_fail('bad_magic', data)!
}

fn test_malformed_bigtiff() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(43)
	data << le32(8)
	expect_fail('bigtiff', data)!
}

fn test_malformed_ifd_out_of_range() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(42)
	data << le32(4)
	expect_fail('ifd_out_of_range', data)!
}

fn test_malformed_missing_width() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(42)
	data << le32(8)
	// IFD with only a Compression tag, no ImageWidth/ImageLength
	data << build_ifd([entry_short(259, 1)], 0)
	expect_fail('missing_width', data)!
}

fn test_malformed_ifd_loop() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(42)
	data << le32(8)
	// IFD whose next pointer points back to itself (offset 8)
	data << build_ifd([entry_short(256, 4)], 8)
	expect_fail('ifd_loop', data)!
}

fn test_malformed_bad_bit_depth() ! {
	mut data := [u8(0x49), u8(0x49)]
	data << le16(42)
	data << le32(8)
	// width=4, length=4, bps=3 (invalid), spp=1, photometric=1
	mut entries := [][]u8{}
	entries << entry_short(256, 4)
	entries << entry_short(257, 4)
	entries << entry_short(258, 3)
	entries << entry_short(277, 1)
	entries << entry_short(262, 1)
	data << build_ifd(entries, 0)
	expect_fail('bad_bit_depth', data)!
}

// Use one-pixel blocks so invalid vector lengths fail before pixel allocation.
fn test_malformed_block_vectors() ! {
	for tiled in [false, true] {
		for planar in [1, 2] {
			for counts in [0, 1] {
				mut entries := [entry_short(256, 2), entry_short(257, 2), entry_short(258, 8),
					entry_short(277, 1), entry_short(262, 1), entry_short(284, planar)]
				offset_tag := if tiled { 324 } else { 273 }
				count_tag := if tiled { 325 } else { 279 }
				entries << entry_short(offset_tag, 0)
				mut count_entry := entry_short(count_tag, 1)
				count_entry[4] = u8(counts)
				entries << count_entry
				if tiled {
					entries << entry_short(322, 1)
					entries << entry_short(323, 1)
				} else {
					entries << entry_short(278, 1)
				}
				mut data := [u8(0x49), 0x49]
				data << le16(42)
				data << le32(8)
				data << build_ifd(entries, 0)
				decode(data) or {
					assert err.msg().contains('arrays do not match'), err.msg()
					continue
				}
				assert false, 'incomplete block vectors must return a decode error'
			}
		}
	}
}

fn test_dimensions_do_not_overflow_decode_buffers() ! {
	mut entries := [entry_short(256, 1), entry_short(257, 1), entry_short(262, 1)]
	for i in 0 .. 2 {
		entries[i][2] = 4 // LONG dimensions, stored inline
		for b in 0 .. 4 {
			entries[i][8 + b] = u8(u32(0x7fffffff) >> (b * 8))
		}
	}
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(8)
	data << build_ifd(entries, 0)
	decode(data) or {
		assert err.msg().contains('supported buffer size'), err.msg()
		return
	}
	assert false, 'oversized dimensions must return a decode error'
}

fn test_packbits_row_padding() ! {
	// Each one-pixel row needs a full byte, even for a single bit per sample.
	for bits in [1, 2, 4] {
		for planar in [planar_chunky, planar_separate] {
			mut data := [u8(0x49), 0x49]
			data << le16(42)
			data << le32(8 + 64)
			for _ in 0 .. 16 {
				data << [u8(0), 0xff, 0, 0]
			}
			data << build_ifd([
				entry_short(tag_image_width, 1),
				entry_short(tag_image_length, 32),
				entry_short(tag_bits_per_sample, bits),
				entry_short(tag_compression, compression_packbits),
				entry_short(tag_photometric, photometric_black_is_zero),
				entry_short(tag_strip_offsets, 8),
				entry_short(tag_rows_per_strip, 32),
				entry_short(tag_strip_byte_counts, 64),
				entry_short(tag_planar_config, planar),
			], 0)
			img := decode(data)!
			assert img.rgba == [u8(255), 255, 255, 255, 0, 0, 0, 255].repeat(16)
		}
	}
}

fn test_lzw_tile_row_padding() ! {
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(14)
	// LZW codes: clear, 0x80, 0x00, end. Pad the IFD to a word boundary.
	data << [u8(0x80), 0x20, 0x00, 0x10, 0x10, 0]
	data << build_ifd([
		entry_short(tag_image_width, 1),
		entry_short(tag_image_length, 2),
		entry_short(tag_bits_per_sample, 1),
		entry_short(tag_compression, compression_lzw),
		entry_short(tag_photometric, photometric_black_is_zero),
		entry_short(tag_tile_width, 1),
		entry_short(tag_tile_length, 2),
		entry_short(tag_tile_offsets, 8),
		entry_short(tag_tile_byte_counts, 5),
	], 0)
	assert decode(data)!.rgba == [u8(255), 255, 255, 255, 0, 0, 0, 255]
}

fn alpha_tiff(photo int, extra int, bits int, samples []int) []u8 {
	spp := if photo == photometric_rgb { 4 } else { 2 }
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(8 + samples.len * (bits / 8))
	for sample in samples {
		if bits == 16 {
			data << le16(sample)
		} else {
			data << u8(sample)
		}
	}
	data << build_ifd([
		entry_short(tag_image_width, samples.len / spp),
		entry_short(tag_image_length, 1),
		entry_short(tag_bits_per_sample, bits),
		entry_short(tag_photometric, photo),
		entry_short(tag_strip_offsets, 8),
		entry_short(tag_samples_per_pixel, spp),
		entry_short(tag_rows_per_strip, 1),
		entry_short(tag_strip_byte_counts, data.len - 8),
		entry_short(tag_extra_samples, extra),
	], 0)
	return data
}

fn test_rgb_alpha() ! {
	samples := [128, 64, 0, 128, 0, 0, 0, 0, 50, 40, 30, 255]
	assert decode(alpha_tiff(photometric_rgb, 1, 8, samples))!.rgba == [u8(255), 128, 0, 128, 0,
		0, 0, 0, 50, 40, 30, 255]
	assert decode(alpha_tiff(photometric_rgb, 2, 8, samples))!.rgba == samples.map(u8(it))
	wide := alpha_tiff(photometric_rgb, 1, 16, [60000, 30000, 50000, 60000])
	assert decode_pages(wide)!.frames[0].image.rgba == [u8(255), 128, 213, 234]
}

fn test_grayscale_alpha() ! {
	assert decode(alpha_tiff(photometric_black_is_zero, 2, 8, [80, 128]))!.rgba == [
		u8(80),
		80,
		80,
		128,
	]
	assert decode(alpha_tiff(photometric_white_is_zero, 2, 8, [80, 128]))!.rgba == [
		u8(175),
		175,
		175,
		128,
	]
	assert decode(alpha_tiff(photometric_black_is_zero, 1, 8, [64, 128]))!.rgba == [
		u8(128),
		128,
		128,
		128,
	]
}

fn test_unspecified_extra_sample() ! {
	assert decode(alpha_tiff(photometric_rgb, 0, 8, [10, 20, 30, 0]))!.rgba == [
		u8(10),
		20,
		30,
		255,
	]
}

fn test_horizontal_predictor_lzw_rgb() ! {
	// Nine-bit LZW codes: clear, two rows of RGB differences, end.
	// The first row is c8 64 32 9c ce e7 00 00 00, the second starts 0a 14 1e 01 02 03.
	strip := [u8(128), 50, 12, 131, 36, 227, 57, 206, 0, 0, 0, 1, 65, 64, 240, 4, 4, 3, 0, 0, 0,
		16, 16]
	mut data := [u8(0x49), 0x49]
	data << le16(42)
	data << le32(32)
	data << strip
	data << u8(0) // Align the directory to a word boundary.
	data << build_ifd([
		entry_short(tag_image_width, 3),
		entry_short(tag_image_length, 2),
		entry_short(tag_bits_per_sample, 8),
		entry_short(tag_compression, compression_lzw),
		entry_short(tag_photometric, photometric_rgb),
		entry_short(tag_strip_offsets, 8),
		entry_short(tag_samples_per_pixel, 3),
		entry_short(tag_rows_per_strip, 2),
		entry_short(tag_strip_byte_counts, strip.len),
		entry_short(tag_predictor, 2),
	], 0)
	img := decode(data)!
	assert img.rgba == [u8(200), 100, 50, 255, 100, 50, 25, 255, 100, 50, 25, 255, 10, 20, 30,
		255, 11, 22, 33, 255, 11, 22, 33, 255]
}

fn test_unsupported_predictor() ! {
	expect_fail('unknown predictor', grayscale_tiff_with_entry(entry_short(tag_predictor, 3)))!
}

fn test_horizontal_predictor_separate_tiles() ! {
	// One big-endian 16-bit tile per channel. Each difference follows its own sample.
	mut d := TiffDecoder{
		data: [u8(255), 255, 0, 2, 1, 0, 0, 1, 0, 1, 255, 255]
	}
	defer { d.cleanup() }
	page := [
		IfdEntry{ tag: tag_tile_width, values: [2] },
		IfdEntry{ tag: tag_tile_length, values: [1] },
		IfdEntry{ tag: tag_tile_offsets, values: [0, 4, 8] },
		IfdEntry{ tag: tag_tile_byte_counts, values: [4, 4, 4] },
		IfdEntry{ tag: tag_predictor, values: [2] },
	]
	d.init_arena(2, 1, 3, 16, 2, 1)!
	planes := d.decode_tiles(page, 2, 1, 3, 16, planar_separate, compression_none)!
	assert planes == [65535, 1, 256, 257, 1, 0]
}
