module slog

import log
import os

// current_record_logger returns the global RecordLogger, creating it on first use.
fn current_record_logger() &RecordLogger {
	default_record_mu.lock()
	defer { default_record_mu.unlock() }
	if default_record_logger == unsafe { nil } {
		mut s := make_shared(os.stderr(), HandlerOptions{}, log.get_level())
		// Until set_record_level is called, the default handler follows the
		// level of the default `log` logger (`log.set_level`/`log.set_logger`).
		s.follow_log_level = true
		default_record_logger = new_logger(&JSONHandler{
			cfg: make_config(s)
		})
	}
	return default_record_logger
}

// set_record_logger replaces the global RecordLogger returned by get_record_logger.
pub fn set_record_logger(l &RecordLogger) {
	default_record_mu.lock()
	defer { default_record_mu.unlock() }
	default_record_logger = l
}

// get_record_logger returns the global RecordLogger. The default one writes JSON
// lines to stderr, is created on first use and follows the level of the default
// `log` logger until set_record_level is called.
pub fn get_record_logger() &RecordLogger {
	return current_record_logger()
}

// set_record_level changes the level of the global structured logger's handler.
pub fn set_record_level(level Level) {
	current_record_logger().href.handler.set_level(level)
}
