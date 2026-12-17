module os

fn test_captured_output_keeps_nul_delimiters_next_to_crlf() {
	raw := '0\t0\t\x00id\x00ids\x000\t0\t\x00go\x00run\x00\r\n\x00'
	assert decode_windows_captured_output(raw) == raw
}

fn test_captured_output_decodes_utf16_without_newlines_and_after_crlf_translation() {
	for raw in ['O\x00K\x00', '\xff\xfeO\x00K\x00', '\xfe\xff\x00O\x00K', '\x00O\x00K'] {
		assert decode_windows_captured_output(raw) == 'OK', raw.hex()
	}
	assert decode_windows_captured_output('O\x00K\x00\r\n\x00') == 'OK\n'
	assert decode_windows_captured_output('A\x00\r\n\x00B\x00\r\n\x00') == 'A\nB\n'
}
