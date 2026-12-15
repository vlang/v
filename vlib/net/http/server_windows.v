module http

import io
import net
import time

struct ServerSocketReader {
	server &Server
mut:
	conn &net.TcpConn
}

// Winsock shutdown can leave select waiting for the peer. Check for server
// shutdown between short waits, keeping the original deadline for the read.
fn (mut r ServerSocketReader) read(mut buf []u8) !int {
	original := r.conn.read_deadline
	deadline := r.conn.read_deadline() or { request_head_deadline(r.conn.read_timeout()) }
	defer { r.conn.set_read_deadline(original) }
	for {
		until := time.now().add(200 * time.millisecond)
		if !deadline.is_zero() && deadline <= until {
			break
		}
		r.conn.set_read_deadline(until)
		r.conn.wait_for_read() or {
			if err.code() != net.err_timed_out_code {
				return err
			}
			if r.server.status() == .closed {
				return io.Eof{}
			}
			continue
		}
		break
	}
	r.conn.set_read_deadline(deadline)
	return r.conn.read(mut buf)
}
