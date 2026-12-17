module log

fn test_global_record_logger_is_created_lazily() {
	// importing log and using the plain logger must not create the record logger
	info('plain message')
	set_level(.warn)
	assert default_record_logger == unsafe { nil }
	l := get_record_logger()
	assert default_record_logger != unsafe { nil }
	// the lazily created logger follows the level of the default logger
	assert !l.enabled(.info)
	assert l.enabled(.warn)
	set_level(.debug)
	assert l.enabled(.debug)
	assert voidptr(get_record_logger()) == voidptr(l)
}
