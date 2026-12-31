import io
import net
import net.http
import time

struct StreamUploadReader {
	request_head chan bool
mut:
	parts [][]u8
}

fn (mut r StreamUploadReader) read(mut buf []u8) !int {
	if r.parts.len == 0 {
		return io.Eof{}
	}
	if r.parts.len == 2 {
		select {
			_ := <-r.request_head {
			}
			5 * time.second {
				return error('server did not receive the request head before the body')
			}
		}
	}
	part := r.parts[0]
	n := io.copy_bytes(mut buf, part)
	if n < part.len {
		r.parts[0] = part[n..]
	} else {
		r.parts.delete(0)
	}
	return n
}

fn receive_stream_upload(mut listener net.TcpListener, request_head chan bool, length i64) ! {
	defer { listener.close() or {} }
	mut conn := listener.accept()!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)
	mut reader := io.new_buffered_reader(reader: conn)
	request_line := reader.read_line()!
	assert request_line == 'PUT /upload HTTP/1.1'
	mut framing := []string{}
	for {
		line := reader.read_line()!
		if line == '' {
			break
		}
		if line.to_lower().starts_with('content-length:') || line.to_lower().starts_with('transfer-encoding:') {
			framing << line.to_lower()
		}
	}
	request_head <- true
	chunked := length == -1
	assert framing == if chunked { ['transfer-encoding: chunked'] } else { ['content-length: 5'] }
	expected := if chunked { '2\r\nab\r\n3\r\ncde\r\n0\r\n\r\n' } else { 'abcde' }
	mut wire := []u8{len: expected.len}
	io.read_full(mut reader, mut wire)!
	assert wire.bytestr() == expected
	conn.write_string('HTTP/1.1 307 Temporary Redirect\r\nLocation: /again\r\nContent-Length: 0\r\nConnection: close\r\n\r\n')!
}

fn test_sends_streamed_body_after_request_head_without_following_redirects() ! {
	for length in [i64(5), -1] {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		listener.set_accept_timeout(5 * time.second)
		port := listener.addr()!.port()!
		request_head := chan bool{cap: 1}
		server := spawn receive_stream_upload(mut listener, request_head, length)
		mut body := StreamUploadReader{
			request_head: request_head
			parts:        ['ab'.bytes(), 'cde'.bytes()]
		}
		req := http.Request{
			url:           'http://127.0.0.1:${port}/upload'
			method:        .put
			read_timeout:  5 * time.second
			write_timeout: 5 * time.second
		}
		resp := req.do_with_body(mut body, length)!
		server.wait()!
		assert resp.status_code == 307
		assert !req.header.contains(.content_length)
		assert !req.header.contains(.transfer_encoding)
	}
}
