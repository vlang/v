// vtest vflags: -autofree -gc none
import net
import net.http
import time

// The client reads a response into a buffer on the stack and passes views of it to the
// progress callbacks. With -autofree, replacing such a view freed it, which aborted every
// request.

struct Progress {
mut:
	raw  []u8
	body []u8
}

fn on_progress(request &http.Request, chunk []u8, _ u64) ! {
	mut progress := unsafe { &Progress(request.user_ptr) }
	progress.raw << chunk
}

fn on_progress_body(request &http.Request, chunk []u8, _ u64, _ u64, _ int) ! {
	mut progress := unsafe { &Progress(request.user_ptr) }
	progress.body << chunk
}

fn serve(mut listener net.TcpListener, parts []string) {
	mut conn := listener.accept() or { return }
	mut buf := []u8{len: 2048}
	conn.read(mut buf) or { return }
	for part in parts {
		conn.write_string(part) or { return }
		// Give the client time to read each part on its own.
		time.sleep(20 * time.millisecond)
	}
	conn.close() or {}
}

fn check_response(parts []string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	server := spawn serve(mut listener, parts)
	mut progress := Progress{}
	response := http.fetch(
		url:              'http://127.0.0.1:${port}/'
		user_ptr:         voidptr(&progress)
		on_progress:      on_progress
		on_progress_body: on_progress_body
	)!
	server.wait()
	listener.close()!
	assert response.status_code == 200
	assert response.body == 'hello'
	assert progress.body.bytestr() == 'hello'
	assert progress.raw.bytestr() == parts.join('')
}

fn test_headers_and_body_in_one_read() {
	check_response(['HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello'])!
}

fn test_headers_end_at_the_end_of_a_read() {
	check_response(['HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\n', 'hello'])!
}

fn test_headers_and_body_split_over_several_reads() {
	check_response(['HTTP/1.1 200 OK\r\nContent-Le', 'ngth: 5\r\nConnection: close\r\n\r', '\nhe',
		'llo'])!
}

fn test_chunked_body() {
	check_response([
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n3\r\nhel\r',
		'\n2\r\nlo\r\n0\r\n\r\n',
	])!
}
