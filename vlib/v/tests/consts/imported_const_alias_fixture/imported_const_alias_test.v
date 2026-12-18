import const_alias_values as cv
import hash.crc32

fn test_imported_const_alias() {
	assert cv.alias == u32(0x12345678)
	assert cv.chained == u32(0x12345678)
	assert cv.expr == u32(0x1234567f)
	base := u32(99)
	assert base == 99
	assert cv.alias == u32(0x12345678)
	assert cv.expr == u32(0x1234567f)
}

fn test_imported_crc32_aliases() {
	assert crc32.crc32c == u32(0x82f63b78)
	assert crc32.crc32k == u32(0xeb31d82e)
	assert crc32.crc32q == u32(0x814141ab)
	assert crc32.crc32q_reflected == u32(0xd5828281)
}
