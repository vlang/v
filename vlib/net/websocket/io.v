module websocket

import net
import net.http
import time

// read_wake_interval bounds each Windows readiness wait of a plain socket reader.
const read_wake_interval = 100 * time.millisecond

fn (ws &Client) has_socket() bool {
	return rlock ws.client_state {
		!ws.client_state.transport_closed && (ws.transport != none || !isnil(ws.conn))
	}
}

// socket_read reads from socket into the provided buffer
fn (mut ws Client) socket_read(mut buffer []u8) !int {
	return ws.socket_read_ptr(buffer.data, buffer.len)
}

// socket_read_ptr reads ahead, retaining unused bytes for the next frame field.
// Like the frame parser, the buffer belongs to the connection's single reader.
fn (mut ws Client) socket_read_ptr(buf_ptr &u8, len int) !int {
	if ws.get_state() in [.closed, .closing] || !ws.has_socket() {
		return error('socket_read_ptr: trying to read a closed socket')
	}
	if len <= 0 {
		return 0
	}
	if ws.read_start == ws.read_end {
		ws.read_start = 0
		ws.read_end = 0
		// Large payloads can go directly into their final allocation.
		if len >= ws.read_buffer.len {
			return ws.socket_read_unbuffered(buf_ptr, len)
		}
		ws.read_end = ws.socket_read_unbuffered(&ws.read_buffer[0], ws.read_buffer.len)!
		if ws.read_end <= 0 {
			ws.read_end = 0
			return 0
		}
	}
	available := ws.read_end - ws.read_start
	count := if available < len { available } else { len }
	unsafe { vmemcpy(buf_ptr, &ws.read_buffer[ws.read_start], count) }
	ws.read_start += count
	return count
}

fn (mut ws Client) socket_read_unbuffered(buf_ptr &u8, len int) !int {
	if mut transport := ws.transport {
		mut buf := unsafe { buf_ptr.vbytes(len) }
		return transport.read(mut buf)
	}
	if ws.is_ssl {
		return ws.ssl_conn.socket_read_into_ptr(buf_ptr, len)
	}
	$if windows {
		ws.wait_for_plain_read()!
	}
	return ws.conn.read_ptr(buf_ptr, len)
}

// wait_for_plain_read waits until the plain socket is readable or close() was requested.
// Winsock does not wake a select() that another thread blocks in when the socket is shut
// down, so the reader waits in short slices and rechecks the close state between them.
// The connection's read deadline or timeout still bounds the whole wait.
fn (mut ws Client) wait_for_plain_read() ! {
	mut conn := ws.conn
	if !conn.is_blocking {
		return
	}
	saved_deadline := conn.read_deadline
	defer {
		conn.read_deadline = saved_deadline
	}
	deadline := if !saved_deadline.is_zero() && saved_deadline != time.unix(0) {
		saved_deadline
	} else if conn.read_timeout > 0 && conn.read_timeout != net.infinite_timeout {
		time.now().add(conn.read_timeout)
	} else {
		time.Time{}
	}
	for {
		if ws.get_state() in [.closed, .closing] {
			return error('socket_read_ptr: trying to read a closed socket')
		}
		slice_end := time.now().add(read_wake_interval)
		limited := !deadline.is_zero() && deadline <= slice_end
		conn.read_deadline = if limited { deadline } else { slice_end }
		conn.wait_for_read() or {
			if limited || err.code() != net.err_timed_out.code() {
				return err
			}
			continue
		}
		return
	}
}

// socket_write writes the provided byte array to the socket
fn (mut ws Client) socket_write(bytes []u8) !int {
	// Serialize complete frames/batches, including control frames from listen().
	lock ws.write_lock {
		if ws.get_state() == .closed || !ws.has_socket() {
			return error('socket_write: trying to write on a closed socket')
		}
		if mut transport := ws.transport {
			return transport.write(bytes)
		}
		if ws.is_ssl {
			return ws.ssl_conn.write(bytes)
		}
		// TcpConn.write already completes short writes. A timeout may follow a
		// partial send: replaying the whole buffer would corrupt frame boundaries.
		return ws.conn.write(bytes)
	}
}

// interrupt_read wakes the reader without releasing its descriptor or TLS state.
fn (mut ws Client) interrupt_read() {
	if ws.transport != none {
		// Custom transports own their cancellation policy: close must wake read.
		ws.shutdown_socket() or {}
	} else if !isnil(ws.conn) {
		net.shutdown(ws.conn.sock.handle)
	}
}

// shutdown_socket releases the socket after its reader and writers have stopped.
fn (mut ws Client) shutdown_socket() ! {
	ws.debug_log('shutting down socket')
	already_closed := lock ws.client_state {
		closed := ws.client_state.transport_closed
		ws.client_state.transport_closed = true
		closed
	}
	if already_closed {
		return
	}
	if mut transport := ws.transport {
		transport.close()!
	} else if ws.is_ssl {
		ws.ssl_conn.shutdown()!
	} else if !isnil(ws.conn) {
		ws.conn.close()!
	}
}

// dial_socket connects tcp socket and initializes default configurations
fn (mut ws Client) dial_socket() !&net.TcpConn {
	tcp_address := '${ws.uri.hostname}:${ws.uri.port}'
	mut t := if ws.proxy_url == '' {
		net.dial_tcp(tcp_address)!
	} else {
		http.dial_tcp_via_proxy(ws.proxy_url, tcp_address)!
	}
	return ws.configure_socket(mut t)
}

// configure_socket takes ownership of a connected TCP candidate, including
// option/TLS setup failures before Client.conn can be assigned.
fn (mut ws Client) configure_socket(mut t net.TcpConn) !&net.TcpConn {
	mut transferred := false
	defer {
		if !transferred { t.close() or {} }
	}
	t.sock.set_option_int(.keep_alive, 1)!
	t.set_read_timeout(ws.read_timeout)
	t.set_write_timeout(ws.write_timeout)
	if ws.is_ssl {
		ws.ssl_conn.connect(mut t, ws.uri.hostname)!
		// SSLConn.connect borrows TCP; a WebSocket owns it until shutdown.
		ws.ssl_conn.owns_socket = true
	}
	transferred = true
	return unsafe { &t }
}
