void verify_layout(void) {
	if (sizeof(PACKET_TYPE) != 5 || offsetof(PACKET_TYPE, value) != 1) abort();
	if (_Alignof(CACHELINE_TYPE) != 64 || sizeof(CACHELINE_TYPE) != 64) abort();
	if (boot_request.revision != 2 || boot_request.id[0] != 0x1234 || boot_request.id[1] != 0xabcd) abort();
	if (request_magic[0] != (u64)0xf6b8f4b39de7d1aeULL || request_magic[1] != (u64)0xfab91a6940fcb9cfULL) abort();
}
