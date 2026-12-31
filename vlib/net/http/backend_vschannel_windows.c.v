// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import time

#flag windows -I @VEXEROOT/thirdparty/vschannel
#flag -l ws2_32 -l crypt32 -l secur32 -l user32
#include "vschannel.c"
// Win7 needs TLS 1.2 selected before Schannel credentials are acquired.
#define vschannel_use_tls12_client_protocol() (protocol = SP_PROT_TLS1_2_CLIENT)

pub struct C.TlsContext {}

const C.vsc_init_resp_buff_size int

fn C.new_tls_context() C.TlsContext
fn C.vschannel_use_tls12_client_protocol()
fn C.vschannel_init(tls_ctx &C.TlsContext, validate_server_certificate C.BOOL)
fn C.vschannel_last_error(tls_ctx &C.TlsContext) int
fn C.vschannel_alpn_supported() int
fn C.vschannel_set_io_timeouts(tls_ctx &C.TlsContext, recv_timeout_ms u32, send_timeout_ms u32)

// vschannel_request_on_open mirrors C.request (declared in builtin/cfns.c.v) but
// runs over an already-open connection. See thirdparty/vschannel/vschannel.c.
fn C.vschannel_request_on_open(&C.TlsContext, &u8, u32, &&char, fn (voidptr, i64) voidptr) i32

fn vschannel_set_timeouts(ctx &C.TlsContext, read_timeout time.Duration, write_timeout time.Duration) {
	C.vschannel_set_io_timeouts(ctx, u32(read_timeout / time.millisecond),
		u32(write_timeout / time.millisecond))
}

// Match the void-pointer allocator callback expected by SChannel.
fn vschannel_realloc(buffer voidptr, new_size i64) voidptr {
	return unsafe { v_realloc(&u8(buffer), int(new_size)) }
}

fn vschannel_ssl_do(req &Request, port int, method Method, host_name string, path string, data string, header Header) !Response {
	// When HTTP/2 is enabled (the default for https), advertise ALPN `h2` and,
	// if the server selects it, speak HTTP/2. Otherwise fall back to HTTP/1.1
	// over the same connection (see vschannel_h2_do). When HTTP/2 is opted out
	// of — or this Windows version's SChannel predates client-side ALPN
	// (pre-8.1), where injecting the ALPN buffer can fail the handshake
	// outright — use the original one-shot HTTP/1.1 path with no ALPN.
	if req.enable_http2 && C.vschannel_alpn_supported() != 0 {
		return vschannel_h2_do(req, port, method, host_name, path, data, header)!
	}
	return vschannel_h1_do(req, port, method, host_name, path, data, header)!
}

// vschannel_h1_do is the original one-shot HTTP/1.1 SChannel request path:
// connect, handshake, send the whole request, read the whole response,
// disconnect. It is used when HTTP/2 is disabled.
fn vschannel_h1_do(req &Request, port int, method Method, host_name string, path string, data string, header Header) !Response {
	mut ctx := C.new_tls_context()
	C.vschannel_use_tls12_client_protocol()
	C.vschannel_init(&ctx, C.BOOL(if req.validate { 1 } else { 0 }))
	wide_host := host_name.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(wide_host) } }
	if C.vschannel_h2_connect(&ctx, port, wide_host) != 0 {
		err_code := C.vschannel_last_error(&ctx)
		C.vschannel_cleanup(&ctx)
		if err_code != 0 {
			return vschannel_handshake_error(err_code)
		}
		return error('http: vschannel connect failed')
	}
	return req.vschannel_h1_on_open(&ctx, method, host_name, port, path, data, header)!
}

// vschannel_h1_on_open runs the one-shot HTTP/1.1 request over a connection that
// vschannel_h2_connect() already opened, used as the fallback when the server
// did not negotiate `h2`. It consumes (and cleans up) `ctx`.
fn (req &Request) vschannel_h1_on_open(ctx &C.TlsContext, method Method, host_name string, port int, path string, data string, header Header) !Response {
	defer {
		C.vschannel_cleanup(ctx)
	}
	sdata := req.build_request_headers_with(method, host_name, port, 443, path, data, header)!
	$if trace_http_request ? {
		eprintln('> ${sdata}')
	}
	vschannel_set_timeouts(ctx, req.read_timeout, req.write_timeout)
	// The streaming writer preserves the Winsock error on a stalled send.
	if C.vschannel_write(ctx, &char(sdata.str), sdata.len) < 0 {
		return vschannel_write_error(ctx)
	}
	if req.body_stream != nil {
		// The writer borrows ctx only for this synchronous body write.
		mut writer := VSchannelRequestWriter{ ctx: unsafe { ctx } }
		req.write_streamed_body(mut writer)!
	}
	// Pass zero request bytes so the one-shot helper only reads the response and closes.
	mut buff := unsafe { &char(malloc_noscan(C.vsc_init_resp_buff_size)) }
	length := C.vschannel_request_on_open(ctx, sdata.str, 0, &buff, vschannel_realloc)
	err_code := C.vschannel_last_error(ctx)
	return req.vschannel_finish_response(&u8(buff), length, err_code)!
}

struct VSchannelRequestWriter {
	ctx &C.TlsContext @[required]
}

fn (mut w VSchannelRequestWriter) write(data []u8) !int {
	n := C.vschannel_write(w.ctx, &char(data.data), data.len)
	if n < 0 {
		return vschannel_write_error(w.ctx)
	}
	return n
}

// vschannel_finish_response turns the raw response buffer produced by the C
// request paths into a parsed Response, firing the progress/finish callbacks.
fn (req &Request) vschannel_finish_response(buff &u8, length int, err_code int) !Response {
	if length <= 0 {
		if err_code != 0 {
			return vschannel_request_error(err_code)
		}
		return error('http: vschannel request failed')
	}
	response_text := unsafe { buff.vstring_with_len(length) }
	if req.on_progress != nil {
		req.on_progress(req, unsafe { buff.vbytes(length) }, u64(length)) or {
			return ProgressCallbackError{ cause: err }
		}
	}
	if req.on_progress_body != nil {
		// This path reads the whole response before parsing it, so the body goes
		// to on_progress_body in one chunk, as the streaming paths send theirs:
		// de-chunked, its content encoding left as sent and not cut at
		// stop_copying_limit.
		streamed := vschannel_parse_response(response_text, err_code, raw_body: true)!
		body_len := u64(streamed.body.len)
		req.on_progress_body(req, streamed.body.bytes(), body_len, body_len, streamed.status_code) or {
			return ProgressCallbackError{
				cause: err
			}
		}
	}
	$if trace_http_response ? {
		eprintln('< ${response_text}')
	}
	if req.on_finish != nil {
		req.on_finish(req, u64(response_text.len))!
	}
	return vschannel_parse_response(response_text, err_code,
		raw_body:                     req.raw_response_body
		max_total_decompressed_bytes: req.max_total_decompressed_bytes
		stop_copying_limit:           req.stop_copying_limit
	)
}
