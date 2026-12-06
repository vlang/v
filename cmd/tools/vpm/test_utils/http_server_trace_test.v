module test_utils

import io
import net
import net.http
import time

struct TraceProbeReader {
mut:
	data      []u8
	offset    int
	fail_code int
}

fn (mut source TraceProbeReader) read(mut buf []u8) !int {
	if source.offset < source.data.len {
		n := copy(mut buf, source.data[source.offset..])
		source.offset += n
		return n
	}
	if source.fail_code != 0 {
		return error_with_code('injected transport failure', source.fail_code)
	}
	return io.Eof{}
}

fn test_trace_preserves_socket_failure_hidden_by_parser() {
	mut trace := &MockHttpReadTrace{ source: TraceProbeReader{ fail_code: 123 } }
	mut reader := io.new_buffered_reader(reader: trace)
	defer { unsafe { reader.free() } }
	if _ := http.parse_request(mut reader) {
		assert false, 'transport failure accepted as an HTTP request'
	} else {
		assert err is io.Eof
		assert err.msg() == ''
	}
	assert trace.failed
	assert !trace.eof
	assert trace.code == 123
	assert trace.message == 'injected transport failure'
	assert trace.calls == 1
	assert trace.bytes == 0
	assert reader.total_read == 0
}

fn test_trace_distinguishes_eof_and_truncated_request() {
	for partial in ['', 'GET / HTTP/1.1\r\nHost: localhost\r\n'] {
		mut trace := &MockHttpReadTrace{ source: TraceProbeReader{ data: partial.bytes() } }
		mut reader := io.new_buffered_reader(reader: trace)
		defer { unsafe { reader.free() } }
		if _ := http.parse_request(mut reader) {
			assert false, 'incomplete HTTP request accepted'
		} else {
			assert err is io.Eof
		}
		assert trace.failed
		assert trace.eof
		assert trace.bytes == partial.len
		assert reader.total_read == partial.len
	}
}

fn test_trace_preserves_successful_parse() {
	data := 'GET /config.json HTTP/1.1\r\nHost: localhost\r\n\r\n'
	mut trace := &MockHttpReadTrace{ source: TraceProbeReader{ data: data.bytes() } }
	mut reader := io.new_buffered_reader(reader: trace)
	defer { unsafe { reader.free() } }
	request := http.parse_request(mut reader)!
	assert request.url == '/config.json'
	assert request.method == .get
	assert !trace.failed
	assert trace.bytes == data.len
	assert trace.calls == 1
}

fn test_trace_distinguishes_real_socket_close_and_timeout() {
	for close_peer in [true, false] {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { listener.close() or {} }
		mut peer := net.dial_tcp(listener.addr()!.str())!
		mut conn := listener.accept()!
		defer { conn.close() or {} }
		conn.set_read_timeout(100 * time.millisecond)
		defer {
			if !close_peer {
				peer.close() or {}
			}
		}
		if close_peer {
			peer.close()!
		}
		mut trace := &MockHttpReadTrace{ source: conn }
		mut reader := io.new_buffered_reader(reader: trace)
		defer { unsafe { reader.free() } }
		if _ := http.parse_request(mut reader) {
			assert false, 'socket without an HTTP request accepted'
		} else {
			assert err is io.Eof
		}
		assert trace.failed
		assert trace.eof == close_peer
		assert trace.calls == 1
		assert trace.bytes == 0
		if !close_peer {
			assert trace.message != ''
		}
	}
}
