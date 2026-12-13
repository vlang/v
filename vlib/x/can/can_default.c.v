module can

import time

const unsupported_msg = 'can: only Linux SocketCAN is supported'

// Bus is a CAN bus connection.
//
// Only Linux provides a transport (SocketCAN). On every other platform the
// type still exists, so importing code compiles, but open always fails.
pub struct Bus {
mut:
	fd int = -1
}

// open connects to the CAN interface `ifname` (for example 'can0').
//
// This is the non-Linux fallback; it always returns an error.
pub fn open(ifname string) !&Bus {
	_ = ifname
	return error(unsupported_msg)
}

// send writes one frame to the bus. This is the non-Linux fallback.
pub fn (mut b Bus) send(frame CanFrame) ! {
	_ = frame
	_ = b
	return error(unsupported_msg)
}

// receive reads one frame from the bus. This is the non-Linux fallback.
pub fn (mut b Bus) receive() !CanFrame {
	_ = b
	return error(unsupported_msg)
}

// set_read_timeout sets the timeout used by receive. This is the non-Linux
// fallback, which has no transport to configure, so it does nothing.
pub fn (mut b Bus) set_read_timeout(d time.Duration) {
	_ = b
	_ = d
}

// close releases the bus. This is the non-Linux fallback.
pub fn (mut b Bus) close() ! {
	_ = b
	return error(unsupported_msg)
}
