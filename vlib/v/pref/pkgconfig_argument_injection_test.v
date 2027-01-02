module pref

fn test_comptime_pkgconfig_value_rejects_option_injection() {
	bad := [
		'--define-variable=prefix=/tmp evil',
		'zlib --libs',
		'--exists zlib',
		'../evil.pc',
		'/tmp/evil.pc',
		'-lfoo',
	]
	for arg in bad {
		assert !comptime_pkgconfig_value(arg), arg
	}
}
