import net.http

fn test_parse_request_str_decodes_chunked_body() {
	req := http.parse_request_str('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n')!
	assert req.data == 'abc'
	plain := http.parse_request_str('POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc')!
	assert plain.data == 'abc'
}
