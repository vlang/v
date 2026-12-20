// vtest vflags: -prealloc
// string.clone() allocates through malloc_string_buffer, which packs string
// bytes with 1-byte alignment under -prealloc. A default-aligned allocation
// would leave padding between consecutive short clones.
module builtin

fn test_prealloc_string_clone_is_byte_packed() {
	src := 'a'
	first := src.clone()
	second := src.clone()
	assert first == 'a'
	assert second == 'a'
	gap := u64(second.str) - u64(first.str)
	assert gap == 2
}
