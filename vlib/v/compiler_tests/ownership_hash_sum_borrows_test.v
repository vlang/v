import os

fn test_ownership_hash_sums_preserve_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_hash_sum_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import crypto.md5
import crypto.sha1
import crypto.sha256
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
	assert adler32.sum(data) == 0x024d0127
	assert crc32.sum(data) == 0x352441c2
	assert crc64.sum(data) == crc64.sum([u8(97), 98, 99])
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
