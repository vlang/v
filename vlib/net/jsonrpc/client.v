module jsonrpc

import io

pub struct ClientConfig {
pub mut:
	stream       io.ReaderWriter
	interceptors Interceptors
}

pub struct Client {
mut:
	pending      []u8
	stream       io.ReaderWriter
	interceptors Interceptors
}

// new_client creates new `jsonrpc.Client` with `stream` to read/write and `interceptors`
pub fn new_client(cfg ClientConfig) Client {
	return Client{
		stream:       cfg.stream
		interceptors: cfg.interceptors
	}
}

// notify sends JSON-RPC 2.0 Notification and returns without waiting for `jsonrpc.Response`
pub fn (mut c Client) notify[T](method string, params T) ! {
	mut req := new_request(method, params, '')
	intercept_request(c.interceptors.request, &req) or { return err }

	mut enc_req := req.encode().bytes()
	intercept_encoded_request(c.interceptors.encoded_request, enc_req) or { return err }

	c.stream.write(enc_req) or { return err }
}

// request sends a request and reads its full response across stream reads.
pub fn (mut c Client) request[T](method string, params T, id string) !Response {
	mut req := new_request(method, params, id)
	intercept_request(c.interceptors.request, &req) or { return err }

	mut enc_req := req.encode().bytes()
	intercept_encoded_request(c.interceptors.encoded_request, enc_req) or { return err }

	c.stream.write(enc_req) or { return err }

	enc_resp := read_message(mut c.stream, mut c.pending)!

	intercept_encoded_response(c.interceptors.encoded_response, enc_resp)

	resp := decode_response(enc_resp.bytestr()) or { return err }

	intercept_response(c.interceptors.response, resp)

	return resp
}

// batch sends requests and reads the full response array across stream reads.
pub fn (mut c Client) batch(reqs []Request) ![]Response {
	mut reqs_str := '['
	mut has_non_notification := false
	for req in reqs {
		intercept_request(c.interceptors.request, &req) or { return err }
		if req.id != '' {
			has_non_notification = true
		}
		reqs_str = reqs_str + req.encode() + ', '
	}

	reqs_str = reqs_str.all_before_last(', ') + ']'
	enc_reqs := reqs_str.bytes()
	intercept_encoded_request(c.interceptors.encoded_request, enc_reqs) or { return err }

	c.stream.write(enc_reqs) or { return err }

	if !has_non_notification {
		return []Response{}
	}

	enc_resp := read_message(mut c.stream, mut c.pending)!

	intercept_encoded_response(c.interceptors.encoded_response, enc_resp)

	mut resps := decode_batch_response(enc_resp.bytestr()) or { return err }

	for mut resp in resps {
		intercept_response(c.interceptors.response, &resp)
	}

	return resps
}

// Track JSON container boundaries across reads. Leave syntax checks to the decoder.
fn read_message(mut stream io.ReaderWriter, mut pending []u8) ![]u8 {
	mut data := []u8{}
	mut chunk := []u8{len: 4096}
	mut depth := 0
	mut quoted := false
	mut escaped := false
	mut headers := false
	mut remaining := 0
	for {
		if pending.len == 0 {
			n := stream.read(mut chunk) or {
				if err is io.Eof && !headers && remaining == 0 && data.len > 0 { return data }
				return err
			}
			if n == 0 {
				if !headers && remaining == 0 && data.len > 0 { return data }
				return io.Eof{}
			}
			pending << chunk[..n]
		}
		for i, b in pending {
			if remaining > 0 {
				data << b
				remaining--
				if remaining == 0 {
					pending.delete_many(0, i + 1)
					return data
				}
				continue
			}
			if data.len == 0 && b in [` `, `\n`, `\r`, `\t`] { continue }
			data << b
			if data.len == 1 && b in [`C`, `c`] {
				headers = true
			}
			if headers {
				if data.len >= 4 && data[data.len - 4..] == [u8(13), 10, 13, 10] {
					for line in data.bytestr().split('\r\n') {
						if line.all_before(':').to_lower() == 'content-length' {
							size := line.all_after(':').trim_space()
							remaining = size.int()
							if remaining <= 0 || remaining.str() != size {
								pending.delete_many(0, i + 1)
								return error('invalid Content-Length')
							}
						}
					}
					if remaining == 0 {
						pending.delete_many(0, i + 1)
						return error('missing Content-Length')
					}
					headers = false
					data.clear()
				}
				continue
			}
			if quoted {
				if escaped {
					escaped = false
				} else if b == `\\` {
					escaped = true
				} else if b == `"` {
					quoted = false
				}
				continue
			}
			match b {
				`"` { quoted = true }
				`{`, `[` { depth++ }
				`}`, `]` { depth-- }
				else {}
			}
			if depth <= 0 {
				pending.delete_many(0, i + 1)
				return data
			}
		}
		pending.clear()
	}
	return data
}
