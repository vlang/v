module picohttpparser

import net

// end() sends exactly the buffered bytes over the socket and returns how many
// it sent. The invalid-socket and SIGPIPE tests only cover the failure path,
// so this uses a live loopback connection to reach the success path.
pub fn test_response_end_sends_the_buffered_bytes() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	port := addr.port()!
	mut client := net.dial_tcp('127.0.0.1:${port}')!
	mut conn := listener.accept()!
	payload := 'HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n'
	mut bytes := payload.bytes()
	mut response := Response{
		fd:        conn.handle
		buf_start: unsafe { &bytes[0] }
		buf:       unsafe { &bytes[0] + bytes.len }
	}
	sent := response.end()
	assert response.pending_bytes() == 0
	assert sent == bytes.len, 'end() sent ${sent}, want ${bytes.len}'
	mut received := []u8{len: bytes.len}
	mut got := 0
	for got < received.len {
		n := client.read(mut received[got..])!
		if n == 0 {
			break
		}
		got += n
	}
	assert got == bytes.len, 'received ${got}, want ${bytes.len}'
	assert received == bytes, 'received "${received.bytestr()}"'
	client.close()!
	conn.close()!
	listener.close()!
}
