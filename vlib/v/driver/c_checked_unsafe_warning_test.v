module driver

fn test_c_checked_unsafe_warning() {
	assert c_checked_unsafe_warning(['checked_unsafe']) == ''
	for defines in [['checked_unsafe', 'gcboehm'], ['checked_unsafe', 'vgc'],
		['checked_unsafe', 'prealloc'], ['checked_unsafe', 'prealloc=true'],
		['checked_unsafe', 'freestanding'], ['checked_unsafe', 'v_bare_libc']] {
		warning := c_checked_unsafe_warning(defines)
		assert warning.starts_with('warning: -checked-unsafe on the C backend keeps index bounds checks only'), warning
		assert warning.contains('pointer'), warning
	}
}
