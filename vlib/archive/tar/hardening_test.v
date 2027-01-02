module tar

import compress.gzip
import os

fn make_tar_header(name string, size u64, typeflag u8) ![]u8 {
	mut block := []u8{len: 512}
	for i, b in name.bytes() {
		if i >= 100 {
			break
		}
		block[i] = b
	}
	tar_put_octal(mut block, 100, 8, 0o644)!
	tar_put_octal(mut block, 124, 12, size)!
	tar_put_octal(mut block, 136, 12, 0)!
	block[156] = typeflag
	for i, c in 'ustar' {
		block[257 + i] = c
	}
	block[263] = `0`
	block[264] = `0`
	mut sum := u64(0)
	for n := 0; n < 512; n++ {
		if n < 148 || n > 155 {
			sum += block[n]
		} else {
			sum += 0x20
		}
	}
	tar_put_octal(mut block, 148, 8, sum)!
	return block
}

fn test_gz_decompression_is_bounded_before_extraction() ! {
	// A small gzip bomb: ~8 KiB compressed, 8 MiB of tar data.
	payload_size := u64(8 * 1024 * 1024)
	mut tar_data := []u8{len: 512 + int(payload_size)}
	header := make_tar_header('bomb.bin', payload_size, `0`)!
	for i := 0; i < 512; i++ {
		tar_data[i] = header[i]
	}
	gz := gzip.compress(tar_data)!
	assert gz.len < 64 * 1024

	dest := os.join_path(os.vtmp_dir(), 'tar_bounded_gz_${os.getpid()}')
	os.mkdir_all(dest)!
	defer {
		os.rmdir_all(dest) or {}
	}
	extract_tar_gz_bytes(gz, dest, ExtractOptions{
		max_total_size: 4096
		max_entries:    8
	}) or {
		assert err.msg().contains('decompressed archive exceeds'), err.msg()
		return
	}
	assert false, 'expected the gzip bomb to be rejected during decompression'
}

fn test_gnu_long_name_size_is_capped() ! {
	// A GNU long-name header claiming 100_000 bytes, with no data blocks.
	header := make_tar_header('././@LongLink', 100_000, `L`)!
	mut archive := []u8{len: 512}
	for i := 0; i < 512; i++ {
		archive[i] = header[i]
	}
	mut reader := new_debug_reader()
	read_tar_bytes(archive, reader) or {
		assert err.msg().contains('long name'), err.msg()
		return
	}
	assert false, 'expected an oversized GNU long-name header to be rejected'
}

fn test_entry_size_is_rejected_before_int_truncation() ! {
	// 12 octal digits (up to 2^36 - 1) do not fit in a 32-bit int.
	header := make_tar_header('huge.bin', 8_589_934_591, `0`)!
	mut archive := []u8{len: 512}
	for i := 0; i < 512; i++ {
		archive[i] = header[i]
	}
	mut reader := new_debug_reader()
	read_tar_bytes(archive, reader) or {
		assert err.msg().contains('size'), err.msg()
		return
	}
	assert false, 'expected an out-of-range tar entry size to be rejected'
}

fn test_chunks_reader_reports_overflow_without_assert() {
	mut reader := &ChunksReader{
		read_block_fn: fn (block []u8) !ReadResult {
			return .continue
		}
	}
	result := reader.read_blocks([]u8{len: reader.buffer.len + 1})
	assert result == .overflow
}
