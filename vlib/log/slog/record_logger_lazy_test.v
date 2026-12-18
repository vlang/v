module slog

import log

fn test_global_record_logger_is_created_lazily() {
	// using the plain logger must not create the record logger
	log.info('plain message')
	log.set_level(.warn)
	assert default_record_logger == unsafe { nil }
	l := get_record_logger()
	assert default_record_logger != unsafe { nil }
	// the lazily created logger follows the level of the default logger
	assert !l.enabled(.info)
	assert l.enabled(.warn)
	log.set_level(.debug)
	assert l.enabled(.debug)
	log.set_level(.error)
	assert !l.enabled(.warn)
	assert voidptr(get_record_logger()) == voidptr(l)
	// an explicit record level stops following the default logger
	set_record_level(.info)
	assert l.enabled(.info)
	log.set_level(.disabled)
	assert l.enabled(.info)
	assert !l.enabled(.debug)
	log.set_level(.info)
}
