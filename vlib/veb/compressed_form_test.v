module veb

import compress.gzip
import compress.zstd
import net.http

struct CompressedFormContext {
	Context
}

struct CompressedFormApp {
	Middleware[CompressedFormContext]
mut:
	calls int
}

@['/echo'; post]
fn (mut app CompressedFormApp) echo(mut ctx CompressedFormContext, name string) Result {
	app.calls++
	return ctx.text(name)
}

fn compressed_form_request(encoding string, media_type string, body string) !http.Request {
	data := if encoding == 'zstd' {
		zstd.compress(body.bytes())!
	} else {
		gzip.compress(body.bytes())!
	}
	return http.Request{
		method: .post
		url:    '/echo'
		header: http.new_header_from_map({
			.content_type:     media_type
			.content_encoding: encoding
		})
		data:   data.bytestr()
	}
}

fn test_decoded_form_is_available_to_handler_arguments() {
	mut app := &CompressedFormApp{}
	app.use(decode_gzip[CompressedFormContext]())
	app.route_use('/echo', decode_zstd[CompressedFormContext]())
	for encoding in ['gzip', 'X-Gzip', 'zstd'] {
		for media_type, body in {
			'application/x-www-form-urlencoded': 'name=Bob+Smith'
			'application/json; charset=utf-8':   '{"name":"Bob Smith"}'
		} {
			req := compressed_form_request(encoding, media_type, body)!
			ctx := render_request[CompressedFormApp, CompressedFormContext](mut app, req)!
			assert ctx.res.status_code == 200
			assert ctx.res.body == 'Bob Smith'
			assert ctx.req.data == body
			assert ctx.form['name'] == 'Bob Smith'
		}
	}
}

fn test_decoded_multipart_form_includes_files() {
	mut app := &CompressedFormApp{}
	app.use(decode_gzip[CompressedFormContext]())
	body := '--abc\r\nContent-Disposition: form-data; name="name"\r\n\r\nBob\r\n' +
		'--abc\r\nContent-Disposition: form-data; name="file"; filename="note.txt"\r\nContent-Type: text/plain\r\n\r\nhello\r\n--abc--\r\n'
	req := compressed_form_request('gzip', 'multipart/form-data; boundary=abc', body)!
	ctx := render_request[CompressedFormApp, CompressedFormContext](mut app, req)!
	assert ctx.res.body == 'Bob'
	assert ctx.files['file'][0].data == 'hello'
}

fn test_compressed_json_requires_decoder_and_valid_object_before_handler() {
	mut app := &CompressedFormApp{}
	req := compressed_form_request('gzip', 'Application/JSON; charset=utf-8', '{"name":"Bob"}')!
	missing := render_request[CompressedFormApp, CompressedFormContext](mut app, req)!
	assert missing.res.status_code == 400
	app.use(decode_gzip[CompressedFormContext]())
	for body in ['{', '[]'] {
		invalid := compressed_form_request('gzip', 'application/json', body)!
		ctx := render_request[CompressedFormApp, CompressedFormContext](mut app, invalid)!
		assert ctx.res.status_code == 400
	}
	assert app.calls == 0
}

fn test_compressed_multipart_validates_boundaries_without_a_decoder() {
	mut app := &CompressedFormApp{}
	for content_type in ['multipart/form-data', 'Multipart/Form-Data; boundary=a; Boundary=b'] {
		req := compressed_form_request('gzip', content_type, 'body')!
		ctx := render_request[CompressedFormApp, CompressedFormContext](mut app, req)!
		assert ctx.res.status_code == 400
	}
	assert app.calls == 0
}
