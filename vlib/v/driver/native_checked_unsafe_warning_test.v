module driver

fn test_native_checked_unsafe_warning() {
	assert native_checked_unsafe_warning(['checked_unsafe']) == ''
	for defines in [['gcboehm'], ['vgc'], ['prealloc'], ['freestanding']] {
		warning := native_checked_unsafe_warning(defines)
		assert warning.starts_with('warning: -checked-unsafe on the native backend keeps index bounds checks only'), warning
		assert warning.contains('pointer'), warning
		assert warning.contains('native Boehm support is currently macOS arm64 only'), warning
	}
}
