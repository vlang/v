module veb

import io
import time

fn test_tls_conn_closed_operations() {
	mut conn := TlsConn{
		conn:   unsafe { nil }
		reader: unsafe { nil }
		closed: true
	}
	mut buf := []u8{len: 4}
	if _ := conn.read(mut buf) {
		assert false, 'closed TLS connection read must fail'
	} else {
		assert err is io.Eof
	}
	if _ := conn.read_with_timeout(mut buf, time.millisecond) {
		assert false, 'closed TLS connection timed read must fail'
	} else {
		assert err is io.Eof
	}
	if _ := conn.write(buf) {
		assert false, 'closed TLS connection write must fail'
	} else {
		assert err.msg() == 'TLS connection is closed'
	}
	conn.close()!
}
