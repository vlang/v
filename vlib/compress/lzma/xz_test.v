module lzma

import os

fn xz_read_testdata(name string) ![]u8 {
	return os.read_bytes(os.join_path(os.dir(@FILE), 'testdata', name))!
}

fn xz_expect_decode_error(data []u8, fragment string) {
	decode_xz(data, default_memlimit) or {
		assert err.msg().contains(fragment), 'error "${err.msg()}" does not mention "${fragment}"'
		return
	}
	assert false, 'expected .xz decoding to fail'
}

fn xz_check_fixture(name string) ! {
	compressed := xz_read_testdata('${name}.xz')!
	expected := xz_read_testdata(name.split('.')[0] + '.bin')!
	decoded := decode_xz(compressed, default_memlimit)!
	assert decoded == expected
}

fn test_xz_text_default() ! {
	xz_check_fixture('text.default')!
}

fn test_xz_binary_default() ! {
	xz_check_fixture('binary.default')!
}

fn test_xz_empty() ! {
	xz_check_fixture('empty.default')!
}

fn test_xz_one_byte() ! {
	xz_check_fixture('one.default')!
}

fn test_xz_zeros() ! {
	xz_check_fixture('zeros.default')!
}

fn test_xz_crc64_check() ! {
	xz_check_fixture('short_text.crc64')!
}

fn test_xz_sha256_check() ! {
	xz_check_fixture('short_text.sha256')!
}

fn test_xz_check_none() ! {
	xz_check_fixture('short_text.no_check')!
}

fn test_xz_concatenated_streams() ! {
	xz_check_fixture('concat.streams')!
}

fn test_xz_rejects_bcj_filter_chain() ! {
	xz_expect_decode_error(xz_read_testdata('text.bcj.xz')!, 'filter')
}

fn test_xz_rejects_bad_magic() ! {
	xz_expect_decode_error(xz_read_testdata('invalid/bad_magic.xz')!, 'magic')
}

fn test_xz_rejects_truncated_input() ! {
	xz_expect_decode_error(xz_read_testdata('invalid/truncated.xz')!, 'truncated')
}

fn test_xz_rejects_corrupted_check() ! {
	xz_expect_decode_error(xz_read_testdata('invalid/bad_footer.xz')!, 'invalid xz stream')
}

fn test_xz_rejects_corrupted_check_field() ! {
	mut compressed := xz_read_testdata('text.default.xz')!
	// The 8-byte CRC64 check sits right after the compressed data.
	compressed[116] ^= 0xff
	xz_expect_decode_error(compressed, 'CRC64')
}

fn test_xz_rejects_corrupted_index() ! {
	mut compressed := xz_read_testdata('text.default.xz')!
	// The last four bytes before the stream footer are the Index CRC32.
	compressed[compressed.len - 16] ^= 0xff
	xz_expect_decode_error(compressed, 'index')
}

fn test_xz_rejects_empty_input() {
	xz_expect_decode_error([]u8{}, 'empty input')
}

fn test_xz_rejects_short_input() {
	xz_expect_decode_error([u8(0xfd), 0x37, 0x7a], 'truncated')
}

fn test_xz_stream_padding() ! {
	compressed := xz_read_testdata('text.default.xz')!
	expected := xz_read_testdata('text.bin')!
	mut padded := compressed.clone()
	padded << [u8(0), 0, 0, 0]
	assert decode_xz(padded, default_memlimit)! == expected
	// Padding between concatenated streams is allowed too.
	concat := xz_read_testdata('concat.streams.xz')!
	mut with_gap := concat[..120].clone()
	with_gap << [u8(0), 0, 0, 0]
	with_gap << concat[120..]
	assert decode_xz(with_gap, default_memlimit)! == xz_read_testdata('concat.bin')!
}

fn test_xz_rejects_partial_stream_padding() ! {
	compressed := xz_read_testdata('text.default.xz')!
	mut padded := compressed.clone()
	padded << [u8(0), 0]
	xz_expect_decode_error(padded, 'padding')
}

fn test_xz_enforces_memlimit() ! {
	compressed := xz_read_testdata('text.default.xz')!
	decode_xz(compressed, 1 << 20) or {
		assert err.msg().contains('memlimit')
		return
	}
	assert false, 'expected the memlimit to be enforced'
}

fn test_xz_through_public_api() ! {
	compressed := xz_read_testdata('text.default.xz')!
	expected := xz_read_testdata('text.bin')!
	decoded := decompress(compressed, format: .xz)!
	assert decoded == expected
}

fn test_lzma2_empty_stream() ! {
	assert decode_lzma2([u8(0x00)], 1 << 12, default_memlimit)! == []u8{}
}

fn test_lzma2_uncompressed_chunk() ! {
	// 0x01: dictionary reset, one byte of uncompressed data, then end marker.
	decoded := decode_lzma2([u8(0x01), 0x00, 0x00, 42, 0x00], 1 << 12, default_memlimit)!
	assert decoded == [u8(42)]
}

fn test_lzma2_rejects_uninitialized_dictionary() {
	decode_lzma2([u8(0x02), 0x00, 0x00, 42, 0x00], 1 << 12, default_memlimit) or {
		assert err.msg().contains('control byte')
		return
	}
	assert false, 'expected an error for an uncompressed chunk without a dictionary reset'
}

fn test_lzma2_rejects_lzma_chunk_without_properties() {
	decode_lzma2([u8(0x80), 0x00, 0x00, 0x00, 0x00, 0x00], 1 << 12, default_memlimit) or {
		assert err.msg().contains('control byte')
		return
	}
	assert false, 'expected an error for an LZMA chunk before any properties were set'
}

fn test_lzma2_rejects_truncated_chunk() {
	decode_lzma2([u8(0x01), 0x00, 0x00], 1 << 12, default_memlimit) or {
		assert err.msg().contains('truncated')
		return
	}
	assert false, 'expected an error for a truncated uncompressed chunk'
}

fn test_lzma2_rejects_missing_end_marker() {
	decode_lzma2([u8(0x01), 0x00, 0x00, 42], 1 << 12, default_memlimit) or {
		assert err.msg().contains('end marker')
		return
	}
	assert false, 'expected an error for a stream without an end marker'
}

fn test_lzma2_rejects_oversized_dictionary() {
	decode_lzma2([u8(0x00)], 0x100000000, default_memlimit) or {
		assert err.msg().contains('4 GiB')
		return
	}
	assert false, 'expected an error for a dictionary bigger than 4 GiB'
}

fn check_xz_two_byte_budget(data []u8) ! {
	// The fixture uses an 8 MiB dictionary. The second byte must be charged
	// together with the first byte even when a new dictionary is started.
	dict := u64(1) << 23
	assert decode_xz(data, dict + 2)! == 'XX'.bytes()
	decode_xz(data, dict + 1) or {
		assert err.msg().contains('memlimit')
		return
	}
	assert false, 'prior decoded output was ignored'
}

fn test_xz_memlimit_covers_concatenated_streams() ! {
	one := xz_read_testdata('one.default.xz')!
	mut data := one.clone()
	data << one
	check_xz_two_byte_budget(data)!
}

fn test_xz_memlimit_covers_multiple_blocks() ! {
	one := xz_read_testdata('one.default.xz')!
	// Duplicate the single 28-byte block, including its padding and CRC64.
	mut data := one[..40].clone()
	data << one[12..40]
	// Index with two records (unpadded size 25, output size 1) and its CRC32.
	data << [u8(0), 2, 25, 1, 25, 1, 0, 0, 0x81, 0xc6, 0xd7, 0xc7]
	// Footer with backward size 2 and the original stream flags.
	data << [u8(0xb1), 0xc4, 0x67, 0xfb, 2, 0, 0, 0, 0, 4, 0x59, 0x5a]
	check_xz_two_byte_budget(data)!
}

fn test_lzma2_memory_budget_survives_dictionary_reset() ! {
	chunks := [u8(1), 0, 0, 65, 1, 0, 0, 66, 0]
	assert decode_lzma2(chunks, 4096, 4098)! == 'AB'.bytes()
	decode_lzma2(chunks, 4096, 4097) or {
		assert err.msg().contains('memlimit')
		return
	}
	assert false, 'dictionary reset discarded the output budget'
}
