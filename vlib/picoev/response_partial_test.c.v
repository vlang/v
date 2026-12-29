// vtest build: linux
module picoev

import net
import pico_http_parser
import time

struct SlowReaderResponse {
	payload string
}

fn write_large_response(data voidptr, _ pico_http_parser.Request, mut res pico_http_parser.Response) {
	test := &SlowReaderResponse(data)
	res.raw(test.payload)
	res.end()
}

fn test_partial_response_resumes_on_writable_events() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	port := listener.addr()!.port()!
	mut client := net.dial_tcp('127.0.0.1:${port}')!
	defer {
		client.close() or {}
	}
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	fd := server.sock.handle
	assert fd >= 0 && fd < max_fds
	setup_sock(fd)!
	size := i32(4096)
	assert C.setsockopt(fd, C.SOL_SOCKET, C.SO_SNDBUF, &size, sizeof(i32)) == 0

	// A nonconstant pattern also catches duplicated or skipped bytes.
	payload := []u8{len: 512 * 1024, init: u8(index % 251)}
	state := &SlowReaderResponse{
		payload: payload.bytestr()
	}
	mut buf := []u8{len: (fd + 1) * 128}
	mut out := []u8{len: (fd + 1) * payload.len}
	mut pv := &Picoev{
		cb:        write_large_response
		user_data: state
		loop:      create_epoll_loop(0)!
		max_read:  128
		max_write: payload.len
		buf:       buf.data
		out:       out.data
	}
	defer {
		close_socket(pv.loop.epoll_fd)
	}
	pv.init()
	assert pv.add(fd, picoev_read, 0, raw_callback) == 0
	client.write_string('GET / HTTP/1.1\r\n\r\n')!
	assert pv.poll_once(2) == 0
	assert pv.file_descriptors[fd].events == picoev_write
	first := pv.pending_writes[fd] or { return error('missing pending write') }
	assert first.pending_bytes() > 0

	// Only start reading after the callback has returned. Drain each batch
	// before polling for more space, without a background thread or sleeps.
	client.set_read_deadline(time.now().add(10 * time.second))
	mut received := []u8{len: payload.len}
	mut got := 0
	for got < payload.len {
		pending := if response := pv.pending_writes[fd] { response.pending_bytes() } else { 0 }
		end := payload.len - pending
		assert end > got
		for got < end {
			n := client.read(mut received[got..end])!
			assert n > 0
			got += n
		}
		if pending > 0 {
			assert pv.poll_once(2) == 0
		}
	}
	assert received == payload
	assert fd !in pv.pending_writes
	assert pv.file_descriptors[fd].events == picoev_read
	assert pv.delete(fd) == 0
}
