import net.http

// RFC 2046 delimits parts only with CRLF, `--` and the boundary,
// so the bare boundary text may appear inside a part.
fn test_parse_multipart_form_keeps_boundary_text_inside_values() {
	boundary := 'XyZ'
	body := '--XyZ\r\nContent-Disposition: form-data; name="note"\r\n\r\nsee XyZ here\r\n--XyZ\r\nContent-Disposition: form-data; name="f"; filename="a.txt"\r\nContent-Type: text/plain\r\n\r\nline --XyZ inside\r\n--XyZ--\r\n'
	form, files := http.parse_multipart_form(body, boundary)
	assert form == {
		'note': 'see XyZ here'
	}
	assert files == {
		'f': [
			http.FileData{
				filename:     'a.txt'
				content_type: 'text/plain'
				data:         'line --XyZ inside'
			},
		]
	}
}
