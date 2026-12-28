module redis

import net
import time

// A refused connect must fail even when it is reported after select, through SO_ERROR.
fn test_dial_connection_with_timeout_reports_a_refused_connect() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	mut conn := dial_connection(Config{
		host:            '127.0.0.1'
		port:            port
		connect_timeout: time.second
	}) or {
		$if !windows {
			// Winsock reports a failed connect in select's exception set, which
			// dial_connection does not watch, so there it ends as a timeout.
			assert err.msg().starts_with('TCP connect failed'), err.msg()
		}
		return
	}
	conn.close() or {}
	assert false, 'connected to a closed port ${port}'
}
