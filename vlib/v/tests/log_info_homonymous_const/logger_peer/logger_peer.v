module logger_peer

import log

const default_logger = setup_default_logger()

fn setup_default_logger() &log.Log {
	return &log.Log{}
}

// logger returns this module's homonymous logger for the regression test.
pub fn logger() &log.Log {
	return default_logger
}
