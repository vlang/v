module driver

fn test_c_standard_options_require_and_consume_values() {
	for option in ['-std', '-c-extensions', '-cxx-std'] {
		assert v3_driver_option_requires_value(option)
		assert v3_driver_option_consumes_value(option)
	}
}

fn test_c_standard_flags_survive_module_cache_refresh() {
	separate := ['-std', 'c11', '-c-extensions', 'iso', '-cxx-std', 'c++20',
		'-strict-c', '-error-c-std-downgrade', '-d', 'standard_refresh_marker']
	joined := ['-std=gnu17', '-c-extensions=iso', '-cxx-std=gnu++20',
		'-strict-c', '-error-c-std-downgrade', '-d', 'standard_refresh_marker']
	for flags in [separate, joined] {
		refreshed := v3_module_cache_refresh_args([...flags, 'example.v'], 'cc',
			[]string{}, []string{})
		assert refreshed.len == flags.len + 2, refreshed.str()
		assert refreshed[..flags.len] == flags, refreshed.str()
		assert refreshed[flags.len] == '-cc'
		assert refreshed.last() != ''
	}
}

fn test_c_standard_flags_survive_live_rebuild_without_program_arguments() {
	flags := ['-std', 'c11', '-c-extensions', 'iso', '-cxx-std', 'c++20',
		'-strict-c', '-error-c-std-downgrade']
	options := v3_live_rebuild_options([...flags, 'run', 'example.v', '--program-option'],
		'cc', []string{})
	assert options == [...flags, '-cc', 'cc'], options.str()
	joined := ['-std=c17', '-c-extensions=iso', '-cxx-std=gnu++20']
	joined_options := v3_live_rebuild_options([...joined, 'run', 'example.v',
		'--program-option'], 'cc', []string{})
	assert joined_options == [...joined, '-cc', 'cc'], joined_options.str()
}
