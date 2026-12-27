module zstd

import os

const samples_folder = os.join_path(os.dir(@FILE), 'samples')
const roundtrip_input = make_roundtrip_input()

fn make_roundtrip_input() []u8 {
	pattern := 'Hello world!'
	mut data := []u8{len: pattern.len * 10_000}
	mut filled := copy(mut data, pattern)
	// Repeat the filled prefix until the fixture is full.
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
	return data
}

fn s(fname string) string {
	return os.join_path(samples_folder, fname)
}

fn test_zstd() {
	assert version_number() >= 10505

	compressed := compress(roundtrip_input)!
	assert decompress(compressed)! == roundtrip_input
}

fn test_zstd_empty_roundtrip() {
	compressed := compress([]u8{})!
	assert decompress(compressed)! == []u8{}
}

fn test_zstd_builds_with_cstrict_on_linux() {
	$if linux {
		root := os.join_path(os.vtmp_dir(), 'zstd_cstrict_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.v')
		executable := os.join_path(root, 'zstd_cstrict')
		os.write_file(source, 'import compress.zstd\n\nfn main() {\n\tprintln(zstd.version_number())\n}\n') or {
			panic(err)
		}
		compile := os.exec([@VEXE, '-cstrict', '-nocache', '-o', executable, source])
		assert compile.exit_code == 0, compile.output
	}
}

fn matches_roundtrip_input(params CompressParams) !bool {
	compressed := compress(roundtrip_input, params)!
	return decompress(compressed)! == roundtrip_input
}

fn test_zstd_deferent_compression_level() {
	levels := [1000, 0, 1, 15]!
	mut jobs := []thread !bool{cap: levels.len}
	for level in levels {
		jobs << spawn matches_roundtrip_input(compression_level: level)
	}
	for i, job in jobs {
		level := levels[i]
		matches := job.wait()!
		assert matches, 'compression level ${level}'
	}
}

fn test_zstd_nb_threads() {
	for threads in [0, 1, 15]! {
		compressed := compress(roundtrip_input, nb_threads: threads)!
		assert decompress(compressed)! == roundtrip_input, 'thread count ${threads}'
	}
}

fn test_zstd_checksum_flag() {
	for checksum in [true, false]! {
		compressed := compress(roundtrip_input, checksum_flag: checksum)!
		assert decompress(compressed)! == roundtrip_input, 'checksum flag ${checksum}'
	}
}

fn test_zstd_deferent_strategy() {
	strategies := [Strategy.default, .fast, .dfast, .greedy, .lazy, .lazy2, .btlazy2, .btopt, .btultra,
		.btultra2]!
	mut jobs := []thread !bool{cap: strategies.len}
	for strategy in strategies {
		jobs << spawn matches_roundtrip_input(strategy: strategy)
	}
	for i, job in jobs {
		strategy := strategies[i]
		matches := job.wait()!
		assert matches, 'strategy ${strategy}'
	}
}

fn compress_file(fname string, oname string, mut buf_in []u8, mut buf_out []u8, params CompressParams) ! {
	mut fin := os.open_file(fname, 'rb')!
	mut fout := os.open_file(oname, 'wb')!
	defer {
		fin.close()
		fout.close()
	}

	mut cctx := new_cctx(params)!
	defer {
		cctx.free_cctx()
	}

	mut last_chunk := false
	mut input := &InBuffer{
		src:  buf_in.data
		size: 0
		pos:  0
	}
	mut output := &OutBuffer{
		dst:  buf_out.data
		size: 0
		pos:  0
	}
	for !last_chunk {
		read_len := fin.read(mut buf_in)!
		last_chunk = read_len < buf_in.len
		mode := if last_chunk {
			EndDirective.end
		} else {
			EndDirective.continue
		}

		mut finished := false
		input.src = buf_in.data
		input.size = uint(read_len)
		input.pos = 0
		for !finished {
			output.dst = buf_out.data
			output.size = uint(buf_out.len)
			output.pos = 0
			remaining := cctx.compress_stream2(output, input, mode)!
			fout.write(buf_out[..int(output.pos)])!
			finished = if last_chunk { remaining == 0 } else { input.pos == input.size }
		}

		if input.pos != input.size {
			return error('Impossible: zstd only returns 0 when the input is completely consumed!')
		}
	}
}

fn decompress_file(fname string, oname string, mut buf_in []u8, mut buf_out []u8, params DecompressParams) ! {
	mut fin := os.open_file(fname, 'rb')!
	mut fout := os.open_file(oname, 'wb')!
	defer {
		fin.close()
		fout.close()
	}

	mut dctx := new_dctx(params)!
	defer {
		dctx.free_dctx()
	}

	mut input := &InBuffer{
		src:  buf_in.data
		size: 0
		pos:  0
	}
	mut output := &OutBuffer{
		dst:  buf_out.data
		size: 0
		pos:  0
	}

	mut last_ret := uint(0)
	for {
		read_len := fin.read(mut buf_in)!
		input.src = buf_in.data
		input.size = uint(read_len)
		input.pos = 0
		for input.pos < input.size {
			output.dst = buf_out.data
			output.size = uint(buf_out.len)
			output.pos = 0
			ret := dctx.decompress_stream(output, input)!
			fout.write(buf_out[..int(output.pos)])!
			last_ret = ret
		}
		if read_len < buf_in.len {
			break
		}
	}
	if last_ret != 0 {
		/* The last return value from DecompressStream did not end on a
         * frame, but we reached the end of the file! We assume this is an
         * error, and the input was truncated.
         */
		return error('EOF before end of stream: ${last_ret}')
	}
}

// zstd stream mode test
fn test_zstd_stream() {
	// The compressed fixture and its decoded contents each fit in 16 KiB.
	buffer_size := 16 * 1024
	mut buf_in := []u8{len: buffer_size}
	mut buf_out := []u8{len: buffer_size}
	source_path := s('tmp_file1')
	compressed_path := s('tmp_file.zstd')
	decoded_path := s('tmp_file2')
	decompress_file(s('readme_level_19.zst'), source_path, mut buf_in, mut buf_out)!
	compress_file(source_path, compressed_path, mut buf_in, mut buf_out,
		compression_level: 6
		nb_threads:        1
		checksum_flag:     true
	)!
	decompress_file(compressed_path, decoded_path, mut buf_in, mut buf_out)!
	file1 := os.read_file(source_path)!
	assert file1.contains('## Acknowledgement')
	assert file1.contains('## Troubleshooting')
	file2 := os.read_file(decoded_path)!
	assert file1 == file2
	os.rm(source_path)!
	os.rm(decoded_path)!
	os.rm(compressed_path)!
}

// store_array compress an `array`'s data, and store it to file `fname`.
// extra compression parameters can be set by `params`
// WARNING: Because struct padding, some data in struct may be marked unused.
// So, when `store_array`, it will cause memory fsanitize fail with 'use-of-uninitialized-value'.
// It can be safely ignored.
// For example, following struct may cause memory fsanitize fail:
// struct MemoryTrace {
// 	operation u8
// 	address   u64
// 	size      u8
// }
// By changing it into following , you can pass the memory fsanitize check :
// struct MemoryTrace {
// 	operation u64
// 	address   u64
// 	size      u64
// }
struct MemoryTrace {
	operation u64
	address   u64
	size      u64
}

fn test_zstd_store_load_array() {
	fname := os.join_path(os.vtmp_dir(), 'zstd_mem_trace_${os.getpid()}.zst')
	defer { os.rm(fname) or {} }
	traces := []MemoryTrace{len: 1000, init: MemoryTrace{
		operation: u64(`L`)
		address:   u64(index)
		size:      u8(index % 8)
	}}
	store_array[MemoryTrace](fname, traces, compression_level: 8)!
	assert load_array[MemoryTrace](fname)! == traces
}

fn test_zstd_store_load_empty_array() {
	fname := os.join_path(os.vtmp_dir(), 'zstd_empty_${os.getpid()}.zst')
	defer { os.rm(fname) or {} }
	empty := []MemoryTrace{}
	store_array[MemoryTrace](fname, empty)!
	assert load_array[MemoryTrace](fname)!.len == 0
}

fn assert_decompress_error(data []u8, reason string) ! {
	decompress(data) or {
		assert err.msg() == reason
		return
	}
	return error('did not error')
}

fn test_zstd_invalid_too_small() {
	assert_decompress_error([]u8{},
		'An error occurred (e.g. invalid magic number, srcSize too small)')!
}

fn test_zstd_invalid_magic_numbers() {
	assert_decompress_error([]u8{len: 100},
		'An error occurred (e.g. invalid magic number, srcSize too small)')!
}

fn test_zstd_invalid_compression() {
	mut data := []u8{len: 100}
	data[0] = 0x1f
	data[1] = 0x8b
	assert_decompress_error(data,
		'An error occurred (e.g. invalid magic number, srcSize too small)')!
}

fn test_zstd_rejects_huge_declared_content_size() {
	// A 13-byte frame header declaring 2^63-1 bytes of content.
	huge := [u8(0x28), 0xb5, 0x2f, 0xfd, 0xe0, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x7f]
	if _ := decompress(huge) {
		assert false, 'decompress accepted a frame declaring 2^63-1 bytes'
	} else {
		assert err.msg().contains('exceeds the maximum')
	}
	// The same header declaring 2^63 bytes, which is negative when cast to int.
	negative := [u8(0x28), 0xb5, 0x2f, 0xfd, 0xe0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80]
	if _ := decompress(negative) {
		assert false, 'decompress accepted a frame declaring 2^63 bytes'
	} else {
		assert err.msg().contains('exceeds the maximum')
	}
}

fn test_zstd_max_output_size() {
	// A highly compressible payload, so the compressed frame is tiny while the
	// declared content size is large.
	input := []u8{len: 256 * 1024, init: u8(0x5a)}
	compressed := compress(input)!
	// One byte below the real size must be rejected from the declared size
	// alone, before the output buffer is allocated.
	if _ := decompress(compressed, max_output_size: u64(input.len) - 1) {
		assert false, 'decompress accepted a frame larger than max_output_size'
	} else {
		assert err.msg().contains('exceeds the maximum')
	}
	// At and above the real size it succeeds.
	for limit in [u64(input.len), u64(input.len) + 1] {
		decoded := decompress(compressed, max_output_size: limit)!
		assert decoded == input, 'max_output_size ${limit}'
	}
}

fn test_zstd_decompress_short_input() {
	// Only one byte of magic: the frame header size must come from data.len,
	// not from a fixed maximum, otherwise the library reads past the buffer.
	if _ := decompress([u8(0x28)]) {
		assert false, 'decompress accepted a 1-byte input'
	} else {
		assert err.msg() == 'An error occurred (e.g. invalid magic number, srcSize too small)'
	}
}

fn test_zstd_load_array_rejects_huge_declared_length() {
	fname := os.join_path(os.vtmp_dir(), 'zstd_bad_len_${os.getpid()}.zst')
	defer {
		os.rm(fname) or {}
	}
	// Valid frames whose first 8 decoded bytes are an absurd array length:
	// 2^64-1 (does not fit in int) and 2^40 (fits, but exceeds the byte cap).
	for payload in [
		[u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff],
		[u8(0x00), 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00],
	] {
		compressed := compress(payload)!
		os.write_file_array(fname, compressed)!
		if _ := load_array[u8](fname) {
			assert false, 'load_array accepted a huge declared length'
		} else {
			assert err.msg().contains('exceeds the maximum') || err.msg().contains('does not fit')
		}
	}
}

fn test_zstd_with_corruption() {
	input := 'Hello world!'.bytes()
	mut compressed := compress(input)!
	// Compression has finished reading the input fixture.
	unsafe { input.free() }
	checksum_error := "Restored data doesn't match checksum"
	for i, reason in ['Data corruption detected', 'Destination buffer is too small',
		'Src size is incorrect', 'Src size is incorrect', checksum_error, checksum_error] {
		offset := 5 + i
		original := compressed[offset]
		compressed[offset] = u8(0x7A)
		assert_decompress_error(compressed, reason)!
		compressed[offset] = original
	}
	compressed[compressed.len - 1] += 1
	assert_decompress_error(compressed, checksum_error)!
}

fn test_new_in_buffer_and_new_out_buffer_roundtrip() {
	src := 'hello zstd buffers'.bytes()
	input := new_in_buffer(src)!
	assert input.src == src.data
	assert input.size == uint(src.len)
	assert input.pos == 0

	mut compressed := []u8{len: 256}
	mut output := new_out_buffer(mut compressed)!
	assert output.dst == compressed.data
	assert output.size == uint(compressed.len)
	assert output.pos == 0

	mut cctx := new_cctx(CompressParams{})!
	defer {
		cctx.free_cctx()
	}
	remaining := cctx.compress_stream2(&output, &input, .end)!
	assert remaining == 0
	assert output.pos > 0
	assert decompress(compressed[..int(output.pos)])! == src
}

fn test_new_buffers_accept_empty_slices() {
	input := new_in_buffer([]u8{})!
	assert input.size == 0
	mut out_data := []u8{}
	output := new_out_buffer(mut out_data)!
	assert output.size == 0
}

fn test_new_buffers_respect_slice_bounds() {
	backing := []u8{len: 16, init: `x`}
	// unsafe: share backing storage without copying, to check the slice bounds.
	part := unsafe { backing[4..10] }
	input := new_in_buffer(part)!
	assert input.src == part.data
	assert input.size == 6

	mut out_backing := []u8{len: 16}
	mut out_part := unsafe { out_backing[2..8] }
	output := new_out_buffer(mut out_part)!
	assert output.dst == out_part.data
	assert output.size == 6
}
