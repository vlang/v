// vtest vflags: -prod
// vtest build: !tinyc
import hash.fnv1a
import io.fs
import os
import v.embed_file

const plain = $embed_file('zlib_data.txt')
const small = $embed_file('live_dir/a.txt', .gzip)
const compressed = $embed_file('zlib_data.txt', .zlib)
const compressed_dir = $embed_dir('zlib_dir', .zlib)
const gzipped = $embed_file('zlib_data.txt', .gzip)
const gzipped_dir = $embed_dir('zlib_dir', .gzip)

fn expected(name string) ![]u8 {
	return os.read_bytes(os.join_path(os.dir(@FILE), name))
}

fn test_embed_file_zlib_round_trip() {
	assert compressed.compression() == 'zlib'
	assert compressed.to_string() == expected('zlib_data.txt')!.bytestr()
}

fn test_embed_dir_zlib_round_trip() {
	assert compressed_dir.files.len == 1
	assert compressed_dir.files[0].file.compression() == 'zlib'
	assert fs.read_file(compressed_dir, 'big.txt')! == expected('zlib_dir/big.txt')!
}

fn test_embed_dir_content_hash() {
	content := expected('zlib_dir/big.txt')!
	hash := compressed_dir.content_hash('big.txt') or { panic('missing content hash') }
	assert hash == fnv1a.sum64(content)
	assert compressed_dir.content_hash('missing') == none
}

fn test_embed_file_gzip_round_trip() {
	assert gzipped.compression() == 'gzip'
	assert gzipped.to_string() == expected('zlib_data.txt')!.bytestr()
}

fn test_embed_dir_gzip_round_trip() {
	assert gzipped_dir.files.len == 1
	assert gzipped_dir.files[0].file.compression() == 'gzip'
	assert fs.read_file(gzipped_dir, 'big.txt')! == expected('zlib_dir/big.txt')!
}

fn test_embed_file_uncompressed_algorithm() {
	assert plain.compression() == 'none'
	assert small.compression() == 'none'
	assert !small.is_compressed()
	assert small.to_string() == expected('live_dir/a.txt')!.bytestr()
}
