module gpio

import time

// This file is compiled on every platform where the Linux GPIO character
// device is unavailable. It keeps the module's public API usable so code can
// be written once and report a clear error at run time.

// open_chip is not supported on this platform.
pub fn open_chip(path string) !&Chip {
	return error(err_unsupported)
}

// request_line is not supported on this platform.
pub fn (mut c Chip) request_line(config LineConfig) !&Line {
	return error(err_unsupported)
}

// get is not supported on this platform.
pub fn (mut l Line) get() ![]bool {
	return error(err_unsupported)
}

// set is not supported on this platform.
pub fn (mut l Line) set(values []bool) ! {
	return error(err_unsupported)
}

// wait_event is not supported on this platform.
pub fn (mut l Line) wait_event(timeout time.Duration) !LineEvent {
	return error(err_unsupported)
}

// close is not supported on this platform.
pub fn (mut l Line) close() ! {
	return error(err_unsupported)
}

// close is not supported on this platform.
pub fn (mut c Chip) close() ! {
	return error(err_unsupported)
}
