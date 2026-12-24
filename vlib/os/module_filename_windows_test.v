import os

fn test_get_module_filename_of_the_current_executable() {
	// A nil module handle selects the executable of the current process.
	name := os.get_module_filename(unsafe { nil })!
	assert name.len > 0
	// The length must be the one of the path, not the size of the internal buffer.
	assert name.len < 4096
	assert !name.contains('\0')
	assert name.to_lower().ends_with('.exe')
	assert os.is_abs_path(name)
	assert os.is_file(name)
}

fn test_get_module_filename_with_an_invalid_handle() {
	os.get_module_filename(unsafe { voidptr(0x12345678) }) or {
		assert err.code() != 0
		return
	}
	assert false, 'an invalid module handle must return an error'
}
