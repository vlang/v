@[has_globals]
module slog

import sync

// default_record_logger is created lazily by get_record_logger, so programs
// that never use the global structured logger do not pay for it.
__global default_record_logger &RecordLogger
__global default_record_mu sync.Mutex

fn init() {
	default_record_mu.init()
}
