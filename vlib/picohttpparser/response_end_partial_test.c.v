// #37515: an answer larger than the socket's send buffer must be sent whole.
// picoev's sockets are non-blocking, so a single send can take only part of
// the buffer; end() has to keep sending and wait for the socket to become
// writable instead of dropping the rest.
module picohttpparser

import net
import time

$if windows {
	#include <winsock2.h>
} $else {
	#include <fcntl.h>
}

// read_all drains `client` into `done`, used by the partial-send test.
fn read_all(client &net.TcpConn, done chan int, len int) {
	// Let the first send fill the socket buffer before draining it, so a
	// single send cannot take the whole payload.
	time.sleep(300 * time.millisecond)
	client.set_read_deadline(time.now().add(10 * time.second))
	mut buf := []u8{len: 65536}
	mut got := 0
	for got < len {
		n := client.read(mut buf) or { break }
		if n == 0 {
			break
		}
		got += n
	}
	done <- got
}

// test_end_sends_past_a_full_socket_buffer uses a 2 MB payload, far beyond the
// loopback send buffer, so one send cannot take all of it.
fn test_end_sends_past_a_full_socket_buffer() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	port := (listener.addr() or { panic(err) }).port() or { panic(err) }
	mut client := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	mut conn := listener.accept() or { panic(err) }
	// non-blocking server side, like picoev's
	$if windows {
		mut mode := u32(1)
		C.ioctlsocket(conn.handle, C.FIONBIO, &mode)
	} $else {
		C.fcntl(conn.handle, C.F_SETFL, C.O_NONBLOCK)
	}
	// a small send buffer, so one send cannot take the whole payload
	mut snb := i32(8192)
	C.setsockopt(conn.handle, C.SOL_SOCKET, C.SO_SNDBUF, &snb, sizeof(i32))
	mut payload := []u8{len: 2 * 1024 * 1024}
	mut res := Response{
		fd:        conn.handle
		buf_start: unsafe { &payload[0] }
		buf:       unsafe { &payload[0] + payload.len }
	}
	mut done := chan int{cap: 1}
	spawn read_all(client, done, payload.len)
	sent := res.end()
	got := <-done
	assert sent == payload.len, 'end() returned ${sent}, want ${payload.len}'
	assert got == payload.len, 'client received ${got} of ${payload.len} bytes'
	client.close() or {}
	conn.close() or {}
	listener.close() or {}
}
