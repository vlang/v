import os

fn test_ownership_hash_sums_preserve_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_hash_sum_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import crypto.blake2b
import crypto.blake2s
import crypto.blake3
import crypto.md5
import crypto.sha1
import crypto.sha256
import crypto.sha3
import crypto.sha512
import hash
import hash.adler32
import hash.crc32
import hash.crc64
import hash.fnv
import hash.fnv1a

fn main() {
	data := [u8(97), 98, 99]
	assert md5.sum(data).hex() == "900150983cd24fb0d6963f7d28e17f72"
	assert sha1.sum(data).hex() == "a9993e364706816aba3e25717850c26c9cd0d89d"
	assert sha256.sum(data).hex() == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
	assert sha256.sum256(data) == sha256.sum(data)
	assert sha256.sum224(data).len == 28
	assert sha512.sum384(data).len == 48
	assert sha512.sum512(data).len == 64
	assert sha512.sum512_224(data).len == 28
	assert sha512.sum512_256(data).len == 32
	assert sha3.sum224(data).len == 28
	assert sha3.sum256(data).len == 32
	assert sha3.sum384(data).len == 48
	assert sha3.sum512(data).len == 64
	assert blake2b.sum160(data).len == 20
	assert blake2b.sum256(data).len == 32
	assert blake2b.sum384(data).len == 48
	assert blake2b.sum512(data).len == 64
	assert blake2s.sum128(data).len == 16
	assert blake2s.sum160(data).len == 20
	assert blake2s.sum224(data).len == 28
	assert blake2s.sum256(data).len == 32
	assert blake3.sum256(data).len == 32
	key := []u8{len: 32}
	assert blake3.sum_keyed256(data, key).len == 32
	assert blake3.sum_derive_key256(data, key).len == 32
	assert key.len == 32
	assert hash.sum64(data, 0) == hash.sum64([u8(97), 98, 99], 0)
	assert adler32.sum(data) == 0x024d0127
	assert adler32.checksum(data) == adler32.sum(data)
	assert crc32.sum(data) == 0x352441c2
	assert crc32.sum_crc32c(data) == crc32.sum_with_poly(crc32.crc32c, data)
	assert crc32.sum_crc32k(data) == crc32.sum_with_poly(crc32.crc32k, data)
	assert crc32.sum_crc32q(data) == crc32.sum_with_poly(crc32.crc32q, data)
	assert crc64.sum(data) == crc64.sum_with_poly(crc64.ecma, data)
	assert fnv.sum32a(data) == fnv1a.sum32(data)
	assert fnv.sum64a(data) == fnv1a.sum64(data)
	assert fnv.sum32(data) == fnv.sum32([u8(97), 98, 99])
	assert fnv.sum64(data) == fnv.sum64([u8(97), 98, 99])
	assert fnv1a.sum32(data) == fnv1a.sum32([u8(97), 98, 99])
	assert fnv1a.sum64(data) == fnv1a.sum64([u8(97), 98, 99])
	assert data == [u8(97), 98, 99]
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

fn test_ownership_user_hash_sum_still_consumes_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_user_hash_sum_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'md5'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'md5', 'md5.v'), 'module md5
pub fn sum(data []u8) int { return data.len }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import md5

fn main() {
	data := [u8(1), 2, 3]
	_ := md5.sum(data)
	assert data.len == 3
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `data`'), out.output
}
