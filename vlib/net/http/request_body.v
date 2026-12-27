module http

import io
import os

@[heap]
struct RequestBodyStream {
	length i64
mut:
	reader io.Reader
}

// do_with_body sends an HTTP/1.1 request, reading its body incrementally.
// A nonnegative length sends exactly that many bytes. Use -1 to send chunked data until EOF.
// The caller owns the reader. The request opens a fresh connection and does not replay the
// reader or follow redirects. Explicit proxies, Expect, and HTTP/2 or HTTP/3 are unsupported.
pub fn (req &Request) do_with_body(mut reader io.Reader, length i64) !Response {
	if length < -1 {
		return error('net.http: streamed body length must be nonnegative or -1')
	}
	if req.version != .v1_1 || req.enable_http2 || req.enable_http3 || req.proxy != nil {
		return error('net.http: streamed request bodies require HTTP/1.1 without a proxy')
	}
	if req.method == .trace || req.data != '' || req.header.contains(.content_length)
		|| req.header.contains(.transfer_encoding) || req.header.contains(.expect) {
		return error('net.http: streamed body conflicts with the request method, data, or headers')
	}
	mut outbound := Request{
		...req
		body_stream:              &RequestBodyStream{ reader: reader, length: length }
		allow_redirect:           false
		max_retries:              1
		disable_connection_reuse: true
	}
	outbound.header.delete(.connection)
	if length >= 0 {
		outbound.header.add_custom('Content-Length', length.str())!
	} else {
		outbound.header.add_custom('Transfer-Encoding', 'chunked')!
	}
	return outbound.do()
}

fn (req &Request) write_streamed_body(mut writer io.Writer) ! {
	mut stream := req.body_stream
	if stream.length >= 0 {
		io.copy_n(mut writer, mut stream.reader, stream.length)!
		return
	}
	mut buf := []u8{len: 32 * 1024}
	for {
		n := stream.reader.read(mut buf) or {
			if err is io.Eof || err is os.Eof {
				break
			}
			return err
		}
		if n <= 0 || n > buf.len {
			return error('net.http: invalid streamed body read count ${n}')
		}
		write_streamed_body_bytes(mut writer, '${n:x}\r\n'.bytes())!
		write_streamed_body_bytes(mut writer, buf[..n])!
		write_streamed_body_bytes(mut writer, '\r\n'.bytes())!
	}
	write_streamed_body_bytes(mut writer, '0\r\n\r\n'.bytes())!
}

fn write_streamed_body_bytes(mut writer io.Writer, data []u8) ! {
	mut offset := 0
	for offset < data.len {
		n := writer.write(data[offset..])!
		if n <= 0 || n > data.len - offset {
			return error('net.http: invalid streamed body write count ${n}')
		}
		offset += n
	}
}
