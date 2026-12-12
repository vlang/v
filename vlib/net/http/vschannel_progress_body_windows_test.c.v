module http

// The one-shot SChannel path (HTTPS with disable_connection_reuse) reads the
// whole response before parsing it. Its body goes to on_progress_body in one
// chunk, whole, even where stop_copying_limit cuts response.body short: that's
// what download_file_with_progress writes to the file.

struct SchannelBodyCapture {
mut:
	calls  int
	data   []u8
	so_far u64
	status int
}

fn schannel_capture_body(req &Request, chunk []u8, body_so_far u64, _ u64, status_code int) ! {
	mut capture := unsafe { &SchannelBodyCapture(req.user_ptr) }
	capture.calls++
	capture.data << chunk
	capture.so_far = body_so_far
	capture.status = status_code
}

fn test_vschannel_one_shot_response_streams_its_whole_body() {
	body := 'abcdefghijklmnopqrstuvwxyz'.repeat(4000)
	response := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	mut capture := SchannelBodyCapture{}
	req := Request{
		stop_copying_limit: 65536
		on_progress_body:   schannel_capture_body
		user_ptr:           voidptr(&capture)
	}
	resp := req.vschannel_finish_response(response.str, response.len, 0)!
	assert resp.body.len == 65536
	assert capture.calls == 1
	assert capture.data.bytestr() == body
	assert capture.so_far == u64(body.len)
	assert capture.status == 200
}

fn test_vschannel_one_shot_chunked_response_streams_its_decoded_body() {
	response := 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n6\r\npedia!\r\n0\r\n\r\n'
	mut capture := SchannelBodyCapture{}
	req := Request{
		on_progress_body: schannel_capture_body
		user_ptr:         voidptr(&capture)
	}
	resp := req.vschannel_finish_response(response.str, response.len, 0)!
	assert resp.body == 'Wikipedia!'
	assert capture.calls == 1
	assert capture.data.bytestr() == 'Wikipedia!'
}
