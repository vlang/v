import const_alias_values
import hash.crc32

fn test_imported_const_alias() {
	assert const_alias_values.alias == u32(0x12345678)
	assert const_alias_values.chained == u32(0x12345678)
	assert const_alias_values.expr == u32(0x1234567f)
	base := u32(99)
	assert base == 99
	assert const_alias_values.alias == u32(0x12345678)
	assert const_alias_values.expr == u32(0x1234567f)
}

fn test_imported_crc32_aliases() {
	assert crc32.crc32c == u32(0x82f63b78)
	assert crc32.crc32k == u32(0xeb31d82e)
	assert crc32.crc32q == u32(0x814141ab)
	assert crc32.crc32q_reflected == u32(0xd5828281)
}
