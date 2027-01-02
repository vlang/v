module sapp

// XGetWindowProperty does not append a NUL byte: the parser must stop at src_len,
// and advancing past a percent escape must not truncate the 64-bit pointer.
fn test_x11_parse_dropped_files_list_is_bounded() {
	mut drop_buf := []u8{len: 2 * 64, init: 0}
	g_sapp_state.drop.max_files = 2
	g_sapp_state.drop.max_path_length = 64
	g_sapp_state.drop.buf_size = drop_buf.len
	g_sapp_state.drop.buffer = &char(drop_buf.data)

	// No trailing NUL, two files, and a percent escape in the first path.
	src := 'file:///tmp/a%20b\nfile:///tmp/c'.bytes()
	assert x11_parse_dropped_files_list(&char(src.data), u64(src.len))
	assert g_sapp_state.drop.num_files == 2
	assert unsafe { cstring_to_vstring(sapp_dropped_file_path_ptr(0)) } == '/tmp/a b'
	assert unsafe { cstring_to_vstring(sapp_dropped_file_path_ptr(1)) } == '/tmp/c'

	// A truncated escape at the end of the property must not read past src_len.
	short := 'file:///tmp/a%2'.bytes()
	assert x11_parse_dropped_files_list(&char(short.data), u64(short.len))
	assert g_sapp_state.drop.num_files == 1
	assert unsafe { cstring_to_vstring(sapp_dropped_file_path_ptr(0)) } == '/tmp/a2'

	// A property shorter than the parser's escape check is accepted.
	minimal := 'file:///tmp/x'.bytes()
	assert x11_parse_dropped_files_list(&char(minimal.data), u64(minimal.len))
	assert g_sapp_state.drop.num_files == 1
	assert unsafe { cstring_to_vstring(sapp_dropped_file_path_ptr(0)) } == '/tmp/x'

	g_sapp_state.drop.buffer = unsafe { nil }
}
