module main

import log

struct Recorder {
mut:
	writes int
}

fn (mut r Recorder) write(buf []u8) !int {
	r.writes++
	return buf.len
}

fn setup_default_logger() &log.Log {
	return &log.Log{}
}

const default_logger = setup_default_logger()

// The direct call must use the const's concrete logger and its output stream.
fn test_direct_call_on_homonymous_user_const() {
	mut rec := &Recorder{}
	mut logger := default_logger
	logger.set_output_stream(rec)
	default_logger.info('direct const call')
	assert rec.writes == 1
}

fn test_log_info_survives_homonymous_user_const() {
	mut rec := &Recorder{}
	mut lg := &log.Log{}
	lg.set_output_stream(rec)
	log.set_logger(lg)
	defer { log.set_logger(log.new_thread_safe_log()) }
	log.info('hello homonymous user const')
	assert rec.writes == 1
}
