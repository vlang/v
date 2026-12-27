module fasthttp

import net
import time

$if linux || bsd {
	const stream_request_limit = 16
	const stream_request_busy_response = 'HTTP/1.1 503 Service Unavailable\r\nContent-Length: 0\r\nConnection: close\r\n\r\n'.bytes()

	// A negative result means the request head is incomplete. Zero keeps the
	// normal framing path (including its standard header and body errors).
	fn (s &Server) selected_stream_head(received []u8) int {
		if s.stream_request == nil {
			return 0
		}
		head := scan_request_head(received, s.max_request_buffer_size)
		if head.head_len == -1 {
			return -1
		}
		if head.head_len < 0 || (!head.chunked && head.content_length <= 0) {
			return 0
		}
		if head.content_length > max_int - head.head_len
			|| (s.max_request_body_size > 0 && head.content_length > s.max_request_body_size) {
			return 0
		}
		return if s.stream_request(received[..head.head_len], s.user_data) {
			head.head_len
		} else {
			0
		}
	}

	// The duplicate is never registered with epoll or kqueue. The reactor closes
	// its descriptor before dispatch, so stale readiness cannot act on the worker's fd.
	fn (s &Server) reserve_stream_socket(fd int) !int {
		mut active_streams := s.active_streams
		if active_streams.add(1) >= stream_request_limit {
			active_streams.sub(1)
			return error('streaming request limit reached')
		}
		dup_fd := C.fcntl(fd, C.F_DUPFD_CLOEXEC, 0)
		if dup_fd < 0 {
			active_streams.sub(1)
			return error('could not duplicate streaming request socket')
		}
		s.begin_request()
		return dup_fd
	}

	fn (s &Server) serve_stream_request(fd int, received []u8) {
		mut conn := &net.TcpConn{
			sock:          net.tcp_socket_from_handle_raw(fd)
			handle:        fd
			is_blocking:   false
			read_timeout:  if s.timeout_in_seconds > 0 {
				s.timeout_in_seconds * time.second
			} else {
				net.infinite_timeout
			}
			write_timeout: if s.timeout_in_seconds > 0 {
				s.timeout_in_seconds * time.second
			} else {
				net.infinite_timeout
			}
		}
		defer {
			// Finish the response direction even if the peer still has unread body bytes.
			net.shutdown(fd, how: .write)
			conn.close() or {}
			mut active_streams := s.active_streams
			active_streams.sub(1)
			s.end_request()
		}
		s.stream_handler(mut conn, received, s.user_data)
	}
}
