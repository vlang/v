// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import io
import net
import net.http.chunked
import net.urllib
import rand
import strings
import time

pub type RequestRedirectFn = fn (request &Request, nredirects int, new_url string) !

// A callback abort is application control flow, not a failed transport that
// can be replayed. Keep its original error until Request.do returns it.
const progress_callback_error_code = -20015

struct ProgressCallbackError {
	cause IError @[required]
}

fn (err ProgressCallbackError) msg() string { return err.cause.msg() }

fn (_ ProgressCallbackError) code() int { return progress_callback_error_code }

pub type RequestProgressFn = fn (request &Request, chunk []u8, read_so_far u64) !

pub type RequestProgressBodyFn = fn (request &Request, chunk []u8, body_read_so_far u64, body_expected_size u64, status_code int) !

pub type RequestFinishFn = fn (request &Request, final_size u64) !

// RequestBodyLimitError is returned when a request body exceeds the configured limit.
pub struct RequestBodyLimitError {
	Error
}

// msg returns why a request body exceeds the configured limit.
pub fn (_ RequestBodyLimitError) msg() string {
	return 'request body exceeds the configured limit'
}

// RequestHeaderLimitError is returned when an HTTP/1 request head exceeds its byte limit.
pub struct RequestHeaderLimitError {
	Error
}

pub fn (_ RequestHeaderLimitError) msg() string {
	return 'request head exceeds the configured limit'
}

struct RequestFramingError {
	Error
}

fn (_ RequestFramingError) msg() string {
	return 'invalid or unsupported request body framing'
}

// Request holds information about an HTTP request (either received by
// a server or to be sent by a client)
pub struct Request {
mut:
	cookies map[string]string
	// ReverseProxy preserves the upstream representation and its encoding headers.
	raw_response_body bool
	body_stream       &RequestBodyStream = unsafe { nil }
pub mut:
	version    Version = .v1_1
	method     Method  = .get
	header     Header
	host       string
	data       string
	url        string
	user_agent string = 'v.http'
	verbose    bool
	// remote_addr is the network address of the peer that sent this request,
	// in `ip:port` form (`[ipv6]:port` for IPv6) -- the equivalent of Go's
	// http.Request.RemoteAddr. `http.Server` fills it in for every request it
	// hands to a `Handler`, over HTTP/1.1 and HTTP/2, plain and TLS, reading it
	// straight off the accepted socket, so a client cannot forge it.
	//
	// It is empty for a request you build yourself to send with the client, and
	// for one served by `veb`, which has its own server: use `ctx.ip()` there.
	//
	// A scoped IPv6 peer keeps its RFC 4007 zone, as in `[fe80::1%3]:8080`;
	// without it a link-local address neither identifies an interface nor can
	// be dialled back. The zone is the numeric interface index.
	//
	// When the server sits behind a reverse proxy this is the proxy's address.
	// Recovering the original client then means trusting a header the proxy set
	// (X-Forwarded-For, X-Real-Ip), which is only safe if nothing but that proxy
	// can reach the server.
	remote_addr string
	user_ptr    voidptr
	proxy       &HttpProxy = unsafe { nil }
	// Read and write timeouts are independent on HTTP and HTTPS connections.
	read_timeout  i64 = 30 * time.second
	write_timeout i64 = 30 * time.second

	validate                 bool = true // abort on an invalid certificate; false skips it, except HTTP/3 which always verifies
	verify                   string // the path to a rootca.pem file, containing trusted CA certificate(s); when empty and validate is true, the OS trust store is used (with an opt-in net.mbedtls.fallback as a last resort)
	cert                     string
	cert_key                 string
	in_memory_verification   bool // if true, verify, cert, and cert_key are read from memory, not from a file
	allow_redirect           bool = true // whether to allow redirect
	max_retries              int  = 5    // outer attempt limit, including the initial attempt; 0 makes one attempt without retrying
	enable_http2             bool // opt in to HTTP/2 for HTTPS: advertise ALPN `h2, http/1.1` and use HTTP/2 if selected. HTTP/1.1 is the default. Ignored for plain http://. Progress callbacks and receive limits work on HTTP/2; on_progress fires per DATA frame payload.
	enable_http3             bool // when true and the URL is https, use HTTP/3 (QUIC over UDP) for this request instead of the TCP-based HTTP/1.1/2 path. **Requires building with `-d http3`**: the QUIC/TLS/QPACK stack is compiled only on demand so ordinary net.http and veb builds do not pay its compile-time cost -- without the flag, an enable_http3 request fails fast with a "not compiled in" error. Opt-in only (default false) and, unlike enable_http2, never automatically probed: UDP has no fast-fail signal the way a closed TCP port does, so there is no automatic fallback to HTTP/1.1/2 if the h3 attempt fails or times out -- that decision is the caller's. Ignored for plain http://. req.cert/req.cert_key (mutual TLS) are not supported by this v1 HTTP/3 client; setting either alongside enable_http3 fails the request immediately rather than silently ignoring them. req.validate is also not honorable yet: net.quic's client TLS stack has no skip-verification mode at all (v1 limitation, unlike the h1/h2 ssl.SSLConn path), so certificate validation is always enforced regardless of this flag. **req.verify is optional for HTTP/3**: when it is empty, net.quic uses the OS CA trust store; if the OS has no trust store, the request fails unless the application installed the opt-in `net.mbedtls.fallback` bundle. An explicitly configured but empty CA file is rejected. Progress callbacks and receive limits apply per DATA chunk on HTTP/3.
	disable_connection_reuse bool // opt out of the shared connection pool: open a fresh connection for this request, send `Connection: close`, and close the connection after the response (the pre-pooling behavior)
	// callbacks to allow custom reporting code to run, while the request is running, and to implement streaming
	on_redirect      RequestRedirectFn     = nil
	on_progress      RequestProgressFn     = nil
	on_progress_body RequestProgressBodyFn = nil
	on_finish        RequestFinishFn       = nil

	stop_copying_limit           i64 = -1 // positive limits cap body bytes copied to the response. Progress callbacks continue until the full response is read
	stop_receiving_limit         i64 = -1 // after this many bytes are received, break out of the loop that reads the response, effectively stopping the request early. No more on_progress callbacks will be fired. The on_finish callback will fire.
	max_total_decompressed_bytes i64 = default_max_total_decompressed_bytes // cumulative decoded-byte limit; per-stage array ceilings still apply
}

@[manualfree]
fn (mut req Request) free() {
	mut freed_ptrs := map[u64]bool{}
	unsafe {
		req.cookies.free()
		for i := 0; i < req.header.cur_pos; i++ {
			mut key := req.header.data[i].key
			mut value := req.header.data[i].value
			key_ptr := u64(uint(key.str))
			if key_ptr !in freed_ptrs {
				key.free()
				freed_ptrs[key_ptr] = true
			}
			value_ptr := u64(uint(value.str))
			if value_ptr !in freed_ptrs {
				value.free()
				freed_ptrs[value_ptr] = true
			}
		}
		mut host := req.host
		host_ptr := u64(uint(host.str))
		if host_ptr !in freed_ptrs {
			host.free()
			freed_ptrs[host_ptr] = true
		}
		mut data := req.data
		data_ptr := u64(uint(data.str))
		if data_ptr !in freed_ptrs {
			data.free()
			freed_ptrs[data_ptr] = true
		}
		mut url := req.url
		url_ptr := u64(uint(url.str))
		if url_ptr !in freed_ptrs {
			url.free()
			freed_ptrs[url_ptr] = true
		}
		mut user_agent := req.user_agent
		user_agent_ptr := u64(uint(user_agent.str))
		if user_agent_ptr !in freed_ptrs {
			user_agent.free()
			freed_ptrs[user_agent_ptr] = true
		}
		// The mirrored `Remote-Addr` header above can share this buffer:
		// set_remote_addr stores the address unchanged as the header value when
		// there is no port to strip. The freed_ptrs guard is what keeps that
		// from being a double free, here as for every other field.
		mut remote_addr := req.remote_addr
		remote_addr_ptr := u64(uint(remote_addr.str))
		if remote_addr_ptr !in freed_ptrs {
			remote_addr.free()
			freed_ptrs[remote_addr_ptr] = true
		}
		mut verify := req.verify
		verify_ptr := u64(uint(verify.str))
		if verify_ptr !in freed_ptrs {
			verify.free()
			freed_ptrs[verify_ptr] = true
		}
		mut cert := req.cert
		cert_ptr := u64(uint(cert.str))
		if cert_ptr !in freed_ptrs {
			cert.free()
			freed_ptrs[cert_ptr] = true
		}
		mut cert_key := req.cert_key
		cert_key_ptr := u64(uint(cert_key.str))
		if cert_key_ptr !in freed_ptrs {
			cert_key.free()
			freed_ptrs[cert_key_ptr] = true
		}
	}
}

// reset frees request-owned data and resets the request to default values.
@[manualfree]
pub fn (mut req Request) reset() {
	req.free()
	req = Request{}
}

// add_header adds the key and value of an HTTP request header
// To add a custom header, use add_custom_header
// CR, LF and NUL in the value are replaced by a space, see `Header.add`
pub fn (mut req Request) add_header(key CommonHeader, val string) {
	req.header.add(key, val)
}

// add_custom_header adds the key and value of an HTTP request header
// This method may fail if the key contains characters that are not permitted
// or the value contains CR, LF or NUL
pub fn (mut req Request) add_custom_header(key string, val string) ! {
	return req.header.add_custom(key, val)
}

// remote_ip returns just the IP part of `req.remote_addr`, without the port,
// for example `127.0.0.1` or `::1`. A scoped IPv6 address keeps its zone
// (`fe80::1%3`), which is part of the address rather than of the port.
// It returns an empty string for a request that was not received by
// `http.Server`. See `Request.remote_addr`.
pub fn (req &Request) remote_ip() string {
	return strip_addr_port(req.remote_addr)
}

// strip_addr_port drops the `:port` suffix of an `ip:port` address, handling
// the bracketed `[::1]:8080` form that IPv6 addresses use. An RFC 4007 zone
// sits inside the brackets (`[fe80::1%3]:8080`), so it survives untouched.
fn strip_addr_port(addr string) string {
	if addr.contains(']:') {
		return addr.all_before(']:').all_after('[')
	}
	if addr.count(':') != 1 {
		// A bare IPv6 address without a port, or an empty string: nothing to strip.
		return addr
	}
	return addr.all_before(':')
}

// set_remote_addr records `addr` (an `ip:port` string read from the accepted
// socket) as the address of the peer that sent this request, and mirrors it
// into the legacy `Remote-Addr` header that the V server has always set.
//
// Any `Remote-Addr` header the client sent is dropped first, in any casing:
// header lookups return the *first* match, so a client that sent its own
// `Remote-Addr` would otherwise shadow the real one and hand every reader a
// forged source address. The header is only a best-effort mirror -- headers
// live in a fixed-size array, so a request that already filled it leaves no
// room -- while `req.remote_addr` is always set.
fn (mut req Request) set_remote_addr(addr string) {
	req.remote_addr = addr
	req.header.remove_custom_all('Remote-Addr')
	if addr == '' {
		return
	}
	if req.header.cur_pos < max_headers {
		req.header.add_custom('Remote-Addr', strip_addr_port(addr)) or {}
	}
}

// add_cookie adds a cookie to the request. The name and value are stored as given,
// and `Request.cookie` returns them unchanged. They are sanitized when the request
// is sent: see `cookie_header_value` for what is written to the Cookie header.
pub fn (mut req Request) add_cookie(c Cookie) {
	req.cookies[c.name] = c.value
}

// cookie returns the named cookie provided in the request or `none` if not found.
// If multiple cookies match the given name, only one cookie will be returned.
pub fn (req &Request) cookie(name string) ?Cookie {
	// TODO(alex) this should work once Cookie is used
	// return req.cookies[name] or { none }

	if value := req.cookies[name] {
		return Cookie{
			name:  name
			value: value
		}
	}
	return none
}

// cookie_header_value returns the value net.http sends in the Cookie header,
// combining request cookies and explicit Cookie field values.
//
// A request cookie (from `add_cookie`, or from `cookies` of `http.fetch`) is written
// as one `name=value` pair. Its value goes through `sanitize_cookie_value`, which
// removes control characters, quotes, semicolons, backslashes and non-ASCII bytes.
// A cookie whose name is empty, or contains `;`, `=`, a space, a control character
// or a non-ASCII byte, is left out: rewriting the name would send another cookie.
// Explicit Cookie field values of the header are appended unchanged.
pub fn (req &Request) cookie_header_value() string {
	return req.cookie_header_value_with_header(req.header)
}

// cookie_header_value_with_header is the only place that turns `req.cookies` into
// header text. The HTTP/1.1, HTTP/2 and HTTP/3 clients and net.http.signature all
// take the value from here, so what it sanitizes is sanitized for all of them.
fn (req &Request) cookie_header_value_with_header(header Header) string {
	mut parts := []string{cap: req.cookies.len + header.values(.cookie).len}
	for key, value in req.cookies {
		if !is_request_cookie_name_writable(key) {
			continue
		}
		parts << '${key}=${sanitize_cookie_value(value)}'
	}
	parts << header.values(.cookie)
	return parts.join('; ')
}

// is_request_cookie_name_writable reports whether `name` can be the name of a
// `name=value` pair in a Cookie header. It has to be a valid cookie name, and it
// must not contain `;` or `=` whatever else `is_cookie_name_valid` lets through:
// a reader ends the pair at the first `;` and the name at the first `=`.
fn is_request_cookie_name_writable(name string) bool {
	return is_cookie_name_valid(name) && !name.contains_any(';=')
}

// cross_origin_redirect_safe_headers lists the fields that may be forwarded
// when a redirect leaves the original origin (or downgrades HTTPS to HTTP).
// Everything else is dropped: Authorization, Proxy-Authorization, Cookie,
// caller-defined credential headers such as X-Api-Key, as well as Host,
// Origin, Referer and hop-by-hop fields. Cookies held in Request.cookies are
// cleared separately on a local copy of the request for the redirected leg.
const cross_origin_redirect_safe_headers = [
	'accept',
	'accept-charset',
	'accept-encoding',
	'accept-language',
	'cache-control',
	'content-encoding',
	'content-language',
	'content-length',
	'content-type',
	'max-forwards',
	'pragma',
	'range',
	'user-agent',
]

// strip_cross_origin_headers keeps only the hop-safe fields on a redirected
// request, dropping credentials and origin-identifying headers so they cannot
// leak to another origin.
fn strip_cross_origin_headers(header Header) Header {
	mut next := Header{}
	for i := 0; i < header.cur_pos; i++ {
		kv := header.data[i]
		if kv.key.to_lower() in cross_origin_redirect_safe_headers {
			next.append(kv.key, kv.value)
		}
	}
	return next
}

// do will send the HTTP request and returns `http.Response` as soon as the response is received
// It returns a `HeaderValueError` if `user_agent` contains CR, LF or NUL.
// When following a redirect to another origin (or from HTTPS down to HTTP),
// credentials from both `Request.header` and `Request.cookies` are dropped and
// are not restored on later hops; the caller's Request is left unchanged.
pub fn (req &Request) do() !Response {
	mut rurl := urllib.parse(req.url) or { return error('http.Request.do: invalid url ${req.url}') }
	mut resp := Response{}
	mut method := req.method
	mut data := req.data
	mut header := req.header
	mut nredirects := 0
	// Credentials are stripped on a local request copy so the caller's Request
	// is not mutated and can be reused for other origins.
	mut redirect_req := Request{}
	mut using_redirect_req := false
	// user_agent is sent as a field value by every protocol version, and it
	// is not stored in a Header, which keeps CR, LF and NUL out of its values.
	check_header_value('User-Agent', req.user_agent)!
	for {
		if nredirects == max_redirects {
			return error('http.request.do: maximum number of redirects reached (${max_redirects})')
		}
		cur_req := if using_redirect_req { &redirect_req } else { req }
		qresp := cur_req.method_and_url_to_response(method, rurl, data, header) or {
			if err is ProgressCallbackError { return err.cause }
			return err
		}
		resp = qresp
		if !req.allow_redirect {
			break
		}
		status := resp.status()
		if status !in [.moved_permanently, .found, .see_other, .temporary_redirect,
			.permanent_redirect] {
			break
		}
		// follow any redirects
		mut redirect_url := resp.header.get(.location) or { '' }
		if redirect_url.len == 0 {
			// a 3xx without a Location header is terminal; hand the response back
			break
		}
		mut qrurl := urllib.URL{}
		if redirect_url.len > 0 && redirect_url[0] == `/` {
			qrurl = rurl.parse(redirect_url) or {
				return error('http.request.do: invalid URL in redirect "${redirect_url}"')
			}
			redirect_url = qrurl.str()
		} else {
			qrurl = urllib.parse(redirect_url) or {
				return error('http.request.do: invalid URL in redirect "${redirect_url}"')
			}
		}
		if req.on_redirect != nil {
			req.on_redirect(req, nredirects, redirect_url)!
		}
		unsafe_redirect := !same_origin(rurl, qrurl)
			|| (rurl.scheme.to_lower() == 'https' && qrurl.scheme.to_lower() != 'https')
		if unsafe_redirect {
			header = strip_cross_origin_headers(header)
			if !using_redirect_req {
				redirect_req = *req
				redirect_req.cookies = map[string]string{}
				using_redirect_req = true
			}
		}
		method, data, header = redirected_request_parts(method, status, data, header)
		rurl = qrurl
		nredirects++
	}
	return resp
}

fn same_origin(first urllib.URL, second urllib.URL) bool {
	return first.scheme.to_lower() == second.scheme.to_lower()
		&& same_origin_hostname(first.hostname(), second.hostname())
		&& effective_port(first) == effective_port(second)
}

fn same_origin_hostname(first string, second string) bool {
	first_zone := first.index('%') or { return first.to_lower() == second.to_lower() }
	second_zone := second.index('%') or { return false }
	return first[..first_zone].to_lower() == second[..second_zone].to_lower()
		&& first[first_zone..] == second[second_zone..]
}

fn effective_port(url urllib.URL) int {
	port := url.port()
	if port != '' {
		return port.int()
	}
	if url.scheme == 'http' {
		return 80
	}
	if url.scheme == 'https' {
		return 443
	}
	return 0
}

fn redirected_request_parts(method Method, status Status, data string, header Header) (Method, string, Header) {
	next_method := redirected_method(method, status)
	if next_method == method {
		return method, data, header
	}
	mut next_header := header
	next_header.delete(.content_length)
	next_header.delete(.content_type)
	next_header.delete(.transfer_encoding)
	return next_method, '', next_header
}

fn redirected_method(method Method, status Status) Method {
	return match status {
		.see_other {
			if method == Method.head {
				Method.head
			} else {
				Method.get
			}
		}
		.moved_permanently, .found {
			if method == Method.post {
				Method.get
			} else {
				method
			}
		}
		else {
			method
		}
	}
}

fn (req &Request) method_and_url_to_response(method Method, url urllib.URL, data string, header Header) !Response {
	host_name := url.hostname()
	scheme := url.scheme
	p := url.escaped_path().trim_string_left('/')
	path := if url.query().len > 0 { '/${p}?${url.query().encode()}' } else { '/${p}' }
	mut nport := url.port().int()
	if nport == 0 {
		if scheme == 'http' {
			nport = 80
		}
		if scheme == 'https' {
			nport = 443
		}
	}
	attempts := if req.max_retries > 1 { req.max_retries } else { 1 }
	if req.proxy == nil && !req.disable_connection_reuse
		&& (scheme == 'http' || scheme == 'https') {
		// Default path: route through the shared connection-pooling Transport,
		// which reuses keep-alive connections across requests to the same origin.
		mut transport := default_transport()
		for i in 0 .. attempts {
			res := transport.round_trip(req, method, scheme, host_name, nport, path, data, header) or {
				if i == attempts - 1 || is_no_need_retry(err) {
					return err
				}
				continue
			}
			return res
		}
		return error('http.request.method_and_url_to_response: exhausted retries')
	}
	// Unlike the pooled transport, these paths do not distinguish pre-send
	// errors from failures after the request may have reached the server.
	unpooled_attempts := if transport_is_idempotent(method) { attempts } else { 1 }
	if scheme == 'https' && req.proxy == nil {
		// println('ssl_do( ${nport}, ${method}, ${host_name}, ${path} )')
		for i in 0 .. unpooled_attempts {
			res := req.ssl_do(nport, method, host_name, path, data, header) or {
				if i == unpooled_attempts - 1 || is_no_need_retry(err) {
					return err
				}
				continue
			}
			return res
		}
	} else if scheme == 'http' && req.proxy == nil {
		// println('http_do( ${nport}, ${method}, ${host_name}, ${path} )')
		for i in 0 .. unpooled_attempts {
			res := req.http_do('${host_name}:${nport}', method, path, data, header) or {
				if i == unpooled_attempts - 1 || is_no_need_retry(err) {
					return err
				}
				continue
			}
			return res
		}
	} else if req.proxy != nil {
		for i in 0 .. unpooled_attempts {
			res := req.proxy.http_do(url, method, path, req, data, header) or {
				if i == unpooled_attempts - 1 || is_no_need_retry(err) {
					return err
				}
				continue
			}
			return res
		}
	}
	return error('http.request.method_and_url_to_response: unsupported scheme: "${scheme}"')
}

fn (req &Request) build_request_headers(method Method, host_name string, port int, path string) !string {
	default_port := if port == 443 { 443 } else { 80 }
	return req.build_request_headers_with(method, host_name, port, default_port, path, req.data,
		req.header)
}

fn (req &Request) build_request_headers_with(method Method, host_name string, port int, default_port int, path string, data string, header Header) !string {
	return req.build_request_headers_opts(method, host_name, port, default_port, path, data,
		header, true)
}

// build_request_headers_opts builds the raw HTTP/1.x request. With
// `connection_close` true it appends `Connection: close` (the historical
// one-shot behavior); the pooled keep-alive path passes false and emits no
// Connection header, leaving the HTTP/1.1 default (keep-alive) in effect and
// respecting any Connection header the caller set themselves.
fn (req &Request) build_request_headers_opts(method Method, host_name string, port int, default_port int, path string, data string, header Header, connection_close bool) !string {
	if method == .trace && data != '' {
		return error('net.http: TRACE requests must not carry a body')
	}
	mut sb := strings.new_builder(4096)
	version := if req.version == .unknown { Version.v1_1 } else { req.version }
	sb.write_string(method.str())
	sb.write_string(' ')
	sb.write_string(path)
	sb.write_string(' ')
	sb.write_string(version.str())
	sb.write_string('\r\n')
	if !header.contains(.host) {
		sb.write_string('Host: ')
		wire_host := authority_host(host_name)
		if port != default_port && port != 0 {
			sb.write_string('${wire_host}:${port}')
		} else {
			sb.write_string(wire_host)
		}
		sb.write_string('\r\n')
	}
	if !header.contains(.user_agent) {
		ua := req.user_agent
		sb.write_string('User-Agent: ')
		sb.write_string(ua)
		sb.write_string('\r\n')
	}
	if req.body_stream == nil && method != .trace && !header.contains(.content_length) {
		// Write Content-Length: 0 even if there's no content, since some APIs
		// stop working without this header.
		sb.write_string('Content-Length: ')
		sb.write_string(data.len.str())
		sb.write_string('\r\n')
	}
	chkey := CommonHeader.cookie.str()
	for key in header.unique_keys() {
		if header_key_eq(key, chkey) {
			continue
		}
		values := header.custom_values(key).map(it.trim_space())
		if values.len > 1 && values.last() == '' {
			// A combined trailing empty member would end in OWS, which parsers
			// remove. Separate lines preserve the empty value for signatures.
			for value in values {
				sb.write_string(key)
				sb.write_string(': ')
				sb.write_string(value)
				sb.write_string('\r\n')
			}
		} else {
			// RFC 9110 §5.2 permits combining repeated field lines with a comma.
			sb.write_string(key)
			sb.write_string(': ')
			sb.write_string(values.join(', '))
			sb.write_string('\r\n')
		}
	}
	sb.write_string(req.build_request_cookies_header_with_header(header))
	if connection_close {
		sb.write_string('Connection: close\r\n')
	}
	sb.write_string('\r\n')
	sb.write_string(data)
	return sb.str()
}

fn (req &Request) build_request_cookies_header() string {
	return req.build_request_cookies_header_with_header(req.header)
}

fn (req &Request) build_request_cookies_header_with_header(header Header) string {
	value := req.cookie_header_value_with_header(header)
	if value == '' && !header.contains(.cookie) {
		return ''
	}
	return 'Cookie: ${value}\r\n'
}

fn (req &Request) http_do(host string, method Method, path string, data string, header Header) !Response {
	host_name, port := net.split_address(host)!
	s := req.build_request_headers_with(method, host_name, port, 80, path, data, header)!
	mut client := net.dial_tcp(host)!
	defer { client.close() or {} }
	client.set_read_timeout(req.read_timeout)
	client.set_write_timeout(req.write_timeout)
	// TODO: this really needs to be exposed somehow
	client.write(s.bytes())!
	if req.body_stream != nil {
		req.write_streamed_body(mut client)!
	}
	$if trace_http_request ? {
		eprint('> ')
		eprint(s)
		eprintln('')
	}
	response_data := req.read_all_from_client_connection(client)!
	response_text := response_data.data.bytestr()
	$if trace_http_response ? {
		eprint('< ')
		eprint(response_text)
		eprintln('')
	}
	if req.on_finish != nil {
		req.on_finish(req, u64(response_text.len))!
	}
	return parse_received_response(response_text, response_data.info)
}

// h1_exchange_tcp sends an already-built HTTP/1.x request over an open TCP
// connection and reads one response, leaving the connection open. The bool
// result reports whether the response was precisely framed, so the connection
// can safely carry another request (see ReceivedResponseInfo.reusable).
fn (req &Request) h1_exchange_tcp(mut client net.TcpConn, raw string) !(Response, bool) {
	client.write(raw.bytes()) or {
		return error_with_code('http.transport: connection write failed: ${err.msg()}', err.code())
	}
	response_data := req.read_all_from_client_connection(client)!
	response_text := response_data.data.bytestr()
	$if trace_http_response ? {
		eprint('< ')
		eprint(response_text)
		eprintln('')
	}
	if req.on_finish != nil {
		req.on_finish(req, u64(response_text.len))!
	}
	resp := parse_received_response(response_text, response_data.info)!
	return resp, response_data.info.reusable
}

// abstract over reading the whole content from TCP or SSL connections:
type FnReceiveChunk = fn (con voidptr, buf &u8, bufsize int) !int

enum ChunkedBodyTrackerState {
	chunk_size
	chunk_data
	chunk_data_crlf_start
	chunk_data_crlf_end
	trailer_line
}

struct ChunkedBodyTracker {
mut:
	state       ChunkedBodyTrackerState = .chunk_size
	line_buf    []u8
	chunk_left  u64
	decoded_len u64
	complete    bool
	invalid     bool
}

fn (mut tracker ChunkedBodyTracker) advance(data []u8, mut decoded []u8) bool {
	if tracker.complete || tracker.invalid || data.len == 0 {
		return tracker.complete
	}
	mut i := 0
	for i < data.len {
		match tracker.state {
			.chunk_size {
				ch := data[i]
				i++
				if ch == `\r` {
					continue
				}
				if ch != `\n` {
					tracker.line_buf << ch
					continue
				}
				chunk_size := parse_chunked_size_line(tracker.line_buf) or {
					tracker.invalid = true
					return false
				}
				tracker.line_buf.clear()
				if chunk_size == 0 {
					tracker.state = .trailer_line
					continue
				}
				tracker.chunk_left = chunk_size
				tracker.state = .chunk_data
			}
			.chunk_data {
				available := data.len - i
				if tracker.chunk_left < u64(available) {
					decoded << data[i..i + int(tracker.chunk_left)]
					tracker.decoded_len += tracker.chunk_left
					i += int(tracker.chunk_left)
					tracker.chunk_left = 0
				} else {
					decoded << data[i..]
					tracker.decoded_len += u64(available)
					tracker.chunk_left -= u64(available)
					i = data.len
				}
				if tracker.chunk_left == 0 {
					tracker.state = .chunk_data_crlf_start
				}
			}
			.chunk_data_crlf_start {
				if data[i] != `\r` {
					tracker.invalid = true
					return false
				}
				i++
				tracker.state = .chunk_data_crlf_end
			}
			.chunk_data_crlf_end {
				if data[i] != `\n` {
					tracker.invalid = true
					return false
				}
				i++
				tracker.state = .chunk_size
			}
			.trailer_line {
				ch := data[i]
				i++
				if ch == `\r` {
					continue
				}
				if ch != `\n` {
					tracker.line_buf << ch
					continue
				}
				if tracker.line_buf.len == 0 {
					tracker.complete = true
					return true
				}
				tracker.line_buf.clear()
			}
		}
	}
	return tracker.complete
}

fn parse_chunked_size_line(line []u8) !u64 {
	mut size := u64(0)
	mut has_digit := false
	for ch in line {
		if ch == `;` {
			break
		}
		if !ch.is_hex_digit() {
			return error('invalid chunk size')
		}
		has_digit = true
		size = (size << 4) | u64(chunked_hex_value(ch))
	}
	if !has_digit {
		return error('invalid chunk size')
	}
	return size
}

fn chunked_hex_value(ch u8) u8 {
	if `0` <= ch && ch <= `9` {
		return ch - `0`
	}
	if `a` <= ch && ch <= `f` {
		return ch - `a` + 10
	}
	if `A` <= ch && ch <= `F` {
		return ch - `A` + 10
	}
	return 0
}

struct ReceivedResponseInfo {
	raw_body                     bool
	headers_end                  int = -1
	is_chunked_transfer          bool
	has_truncated_body           bool
	body_is_dechunked            bool
	stop_copying_limit           i64 = -1
	max_total_decompressed_bytes i64 = default_max_total_decompressed_bytes
	// reusable is true when the read loop terminated via precise response
	// framing (Content-Length satisfied, chunked transfer complete, or a
	// no-body status), meaning the connection holds no response leftovers and
	// can safely carry another request. EOF-terminated or truncated reads
	// leave it false.
	reusable bool
}

fn parse_received_response(response_text string, info ReceivedResponseInfo) !Response {
	mut response := if info.body_is_dechunked {
		parse_response_with_options(response_text[..info.headers_end],
			raw_body:                     info.raw_body
			headers_only:                 true
			max_total_decompressed_bytes: info.max_total_decompressed_bytes
			stop_copying_limit:           info.stop_copying_limit
			input_truncated:              info.has_truncated_body
		)!
	} else {
		parse_response_with_options(response_text,
			raw_body:                     info.raw_body
			max_total_decompressed_bytes: info.max_total_decompressed_bytes
			stop_copying_limit:           info.stop_copying_limit
			input_truncated:              info.has_truncated_body
		)!
	}
	if info.body_is_dechunked {
		// Chunk framing is already removed, but Content-Encoding still applies.
		body := response_text[info.headers_end..]
		response.body = if info.raw_body {
			body
		} else {
			decode_response_body(body, response.header.get(.content_encoding) or { '' },
				info.max_total_decompressed_bytes, info.stop_copying_limit,
				info.has_truncated_body)!
		}
	}
	// A complete compressed body can expand beyond the copying limit.
	if info.stop_copying_limit > 0 && response.body.len > info.stop_copying_limit {
		response.body = response.body[..int(info.stop_copying_limit)]
	}
	return response
}

// response_has_no_body returns true when the HTTP method or status code
// guarantees that no response body is sent (HEAD requests, 1xx informational,
// 204 No Content, 304 Not Modified). For these, a `Content-Length` header
// describes the body that *would* have been sent for a GET, so it must not
// drive read termination or completion validation. (RFC 7230 §3.3.3)
fn response_has_no_body(method Method, status_code int) bool {
	if method == .head {
		return true
	}
	return status_code in [101, 102, 103, 204, 304]
}

fn validate_received_response_completion(has_content_length bool, expected_size u64, body_so_far u64, is_chunked_transfer bool, chunked_complete bool) ! {
	if has_content_length && body_so_far < expected_size {
		return error('http.request: response body ended early: received ${body_so_far} of ${expected_size} bytes')
	}
	if is_chunked_transfer && !chunked_complete {
		return error('http.request: incomplete chunked response')
	}
}

fn (req &Request) receive_all_data_from_cb_in_builder(mut content strings.Builder, con voidptr, receive_chunk_cb FnReceiveChunk) !ReceivedResponseInfo {
	mut buff := [bufsize]u8{}
	bp := unsafe { &buff[0] }
	mut readcounter := 0
	mut body_pos := u64(0)
	mut headers_end := -1
	mut expected_size := u64(0)
	mut has_content_length := false
	mut is_chunked_transfer := false
	mut chunked_body_tracker := ChunkedBodyTracker{}
	mut header_buf := strings.new_builder(1024)
	mut old_len := u64(0)
	mut new_len := u64(0)
	mut status_code := -1
	mut has_truncated_body := false
	mut framed_complete := false
	// The bytes read past any interim responses are this loop's first input.
	pending, pending_eof := req.read_past_interim_responses(con, receive_chunk_cb, bp)!
	mut pending_pos := 0
	for {
		readcounter++
		mut len := 0
		mut at_eof := false
		if pending_pos < pending.len {
			len = if pending.len - pending_pos < bufsize {
				pending.len - pending_pos
			} else {
				bufsize
			}
			unsafe { vmemcpy(bp, &pending[pending_pos], len) }
			pending_pos += len
		} else if pending_eof {
			at_eof = true
		} else {
			len = receive_chunk_cb(con, bp, bufsize) or {
				if err !is io.Eof {
					return err
				}
				at_eof = true
				0
			}
		}
		$if debug_http ? {
			eprintln('ssl_do, read ${readcounter:4d} | len: ${len}')
			eprintln('-'.repeat(20))
			eprintln(unsafe { tos(bp, len) })
			eprintln('-'.repeat(20))
		}
		if at_eof || len <= 0 {
			body_so_far := if headers_end >= 0 && old_len > body_pos {
				old_len - body_pos
			} else {
				u64(0)
			}
			if !response_has_no_body(req.method, status_code) {
				validate_received_response_completion(has_content_length, expected_size,
					body_so_far, is_chunked_transfer, chunked_body_tracker.complete)!
			}
			break
		}
		new_len = old_len + u64(len)
		// Note: `schunk` and `bchunk` are used as convenient stack located views to the currently filled part of `buff`:
		schunk := unsafe { bp.vstring_literal_with_len(len) }
		mut bchunk := unsafe { bp.vbytes(len) }
		if readcounter == 1 {
			http_line := schunk.all_before('\r\n')
			status_code = http_line.all_after(' ').all_before(' ').int()
		}
		if req.on_progress != nil {
			req.on_progress(req, bchunk, u64(new_len)) or { return ProgressCallbackError{ cause: err } }
		}
		if headers_end < 0 {
			unsafe { header_buf.write_ptr(bp, len) }
			if header_buf.len >= headers_body_boundary.len {
				header_str := header_buf.bytestr()
				hidx := header_str.index_(headers_body_boundary)
				if hidx >= 0 {
					headers_end = hidx + headers_body_boundary.len
					body_pos = u64(headers_end)
					for line in header_str[..hidx].split('\r\n') {
						if line.len == 0 {
							continue
						}
						low := line.to_lower()
						if low.starts_with('content-length:') {
							raw_cl := line.all_after(':').trim_space()
							expected_size = parse_response_content_length(raw_cl)!
							has_content_length = true
						} else if low.starts_with('transfer-encoding:')
							&& has_header_token(line.all_after(':').trim_space(), 'chunked') {
							is_chunked_transfer = true
						}
					}
					if is_chunked_transfer {
						has_content_length = false
					}
				}
			}
		}
		if headers_end < 0 {
			bchunk = []u8{}
		} else if old_len < u64(headers_end) {
			header_bytes_in_chunk := int(u64(headers_end) - old_len)
			if header_bytes_in_chunk >= len {
				bchunk = []u8{}
			} else {
				bchunk = unsafe { (&u8(bchunk.data) + header_bytes_in_chunk).vbytes(len - header_bytes_in_chunk) }
			}
		}
		mut body_so_far := u64(0)
		if headers_end >= 0 && new_len > body_pos {
			body_so_far = u64(new_len) - body_pos
		}
		mut progress_body_so_far := body_so_far
		mut chunked_complete := false
		mut dechunked := []u8{}
		if is_chunked_transfer {
			chunked_complete = chunked_body_tracker.advance(bchunk, mut dechunked)
			progress_body_so_far = chunked_body_tracker.decoded_len
			if req.on_progress_body != nil && dechunked.len > 0 {
				req.on_progress_body(req, dechunked, progress_body_so_far, expected_size,
					status_code) or { return ProgressCallbackError{ cause: err } }
			}
		} else if req.on_progress_body != nil {
			req.on_progress_body(req, bchunk, progress_body_so_far, expected_size, status_code) or { return ProgressCallbackError{ cause: err } }
		}
		if headers_end < 0 || req.stop_copying_limit <= 0 {
			unsafe { content.write_ptr(bp, len) }
		} else {
			// Preserve every header byte, even when the limit is small or the
			// headers span multiple reads. Chunk framing does not count toward the limit.
			if old_len < body_pos {
				unsafe { content.write_ptr(bp, int(body_pos - old_len)) }
			}
			body_chunk := if is_chunked_transfer { dechunked } else { bchunk }
			copied_body_len := i64(content.len - headers_end)
			remaining := req.stop_copying_limit - copied_body_len
			copy_len := if remaining <= 0 {
				0
			} else if remaining < body_chunk.len {
				int(remaining)
			} else {
				body_chunk.len
			}
			content.write(body_chunk[..copy_len])!
			if copy_len < body_chunk.len {
				has_truncated_body = true
			}
		}
		if is_chunked_transfer && chunked_complete {
			framed_complete = true
			break
		}
		if headers_end >= 0 && response_has_no_body(req.method, status_code) {
			// HEAD / 1xx / 204 / 304: response body is forbidden by the spec, so
			// stop as soon as the headers terminator is in. Any `Content-Length`
			// describes a body that will never be sent.
			framed_complete = true
			break
		}
		if has_content_length && body_so_far >= expected_size {
			// The framing is satisfied even when expected_size == 0: on a
			// keep-alive connection the server sends nothing further, so waiting
			// for EOF here would stall until the read timeout.
			// A response carrying MORE body bytes than its declared
			// Content-Length is malformed: the stream position is no longer
			// trustworthy, so such a connection must never be reused.
			framed_complete = body_so_far == expected_size
			break
		}
		if req.stop_receiving_limit > 0 && new_len > req.stop_receiving_limit {
			has_truncated_body = true
			break
		}
		old_len = new_len
	}
	return ReceivedResponseInfo{
		raw_body:                     req.raw_response_body
		headers_end:                  headers_end
		is_chunked_transfer:          is_chunked_transfer
		body_is_dechunked:            is_chunked_transfer && req.stop_copying_limit > 0
		stop_copying_limit:           req.stop_copying_limit
		max_total_decompressed_bytes: req.max_total_decompressed_bytes
		has_truncated_body:           has_truncated_body
		reusable:                     framed_complete
	}
}

// read_past_interim_responses reads the start of a response and drops the
// interim (1xx) responses that may precede the final one, such as `100
// Continue` or `103 Early Hints` (RFC 9110 §15.2). `101 Switching Protocols`
// is final: it ends HTTP/1.1 on the connection. It returns the bytes read
// after the last interim response, which begin the final response, and
// whether the connection ended. Interim responses are not passed to the
// progress callbacks; more than `stop_receiving_limit` bytes of them is an
// error.
fn (req &Request) read_past_interim_responses(con voidptr, receive_chunk_cb FnReceiveChunk, bp &u8) !([]u8, bool) {
	mut buf := []u8{}
	mut dropped := i64(0)
	for {
		if buf.len >= interim_status_prefix_len {
			if !starts_with_interim_status(buf) {
				return buf, false
			}
			head_end := buf.bytestr().index_(headers_body_boundary)
			if head_end >= 0 {
				head_len := head_end + headers_body_boundary.len
				dropped += head_len
				buf = buf[head_len..].clone()
				continue
			}
		}
		if req.stop_receiving_limit > 0 && dropped + buf.len > req.stop_receiving_limit {
			return error('http.request: the interim responses exceed stop_receiving_limit')
		}
		len := receive_chunk_cb(con, bp, bufsize) or {
			if err is io.Eof {
				return buf, true
			}
			return err
		}
		if len <= 0 {
			return buf, true
		}
		unsafe { buf.push_many(bp, len) }
	}
	return buf, false
}

// interim_status_prefix_len is the length of `HTTP/1.1 1xx`, enough of a
// status line to tell an interim response.
const interim_status_prefix_len = 12

// starts_with_interim_status reports whether buf begins with the status line
// of an interim response: `HTTP/1.x 1xx`, other than 101.
fn starts_with_interim_status(buf []u8) bool {
	if buf.len < interim_status_prefix_len || buf[..7].bytestr() != 'HTTP/1.'
		|| !buf[7].is_digit() || buf[8] != ` ` || buf[9] != `1` || !buf[10].is_digit()
		|| !buf[11].is_digit() {
		return false
	}
	return !(buf[10] == `0` && buf[11] == `1`)
}

fn read_from_tcp_connection_cb(con voidptr, buf &u8, bufsize int) !int {
	mut r := &net.TcpConn(con)
	return r.read_ptr(buf, bufsize)
}

struct ReceivedResponseBuffer {
	data []u8
	info ReceivedResponseInfo
}

fn (req &Request) read_all_from_client_connection(r &net.TcpConn) !ReceivedResponseBuffer {
	mut content := strings.new_builder(4096)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(r),
		read_from_tcp_connection_cb)!
	return ReceivedResponseBuffer{
		data: content
		info: info
	}
}

// referer returns 'Referer' header value of the given request
pub fn (req &Request) referer() string {
	return req.header.get(.referer) or { '' }
}

// parse_request parses a raw HTTP request into a Request object.
// See also: `parse_request_head`, which parses only the headers.
pub fn parse_request(mut reader io.BufferedReader) !Request {
	return parse_request_with_body_limit(mut reader, default_max_http1_request_body_size)
}

// parse_request_with_body_limit parses a request with an explicit body limit.
// The limit applies to Content-Length bodies and to decoded chunked bodies.
// A limit of 0 allows any body size; a negative limit returns an error.
pub fn parse_request_with_body_limit(mut reader io.BufferedReader, max_body_size int) !Request {
	if max_body_size < 0 {
		return error('max_body_size must be 0 (unlimited) or a positive number of bytes')
	}
	mut request := parse_request_head(mut reader)!
	return parse_request_body_with_limit(mut reader, mut request, max_body_size)
}

fn parse_request_with_body_limit_and_timeout(mut reader io.BufferedReader, max_body_size int, mut conn RequestReadDeadlineSetter, read_header_timeout time.Duration) !Request {
	return parse_request_with_body_limit_and_deadline(mut reader, max_body_size, mut conn,
		request_head_deadline(read_header_timeout))
}

fn parse_request_with_body_limit_and_deadline(mut reader io.BufferedReader, max_body_size int, mut conn RequestReadDeadlineSetter, deadline time.Time) !Request {
	if max_body_size < 0 {
		return error('max_body_size must be 0 (unlimited) or a positive number of bytes')
	}
	mut request := parse_request_head_with_deadline(mut reader, mut conn, deadline)!
	return parse_request_body_with_limit(mut reader, mut request, max_body_size)
}

fn parse_request_body_with_limit(mut reader io.BufferedReader, mut request Request, max_body_size int) !Request {
	transfer_encoding_values := request.header.values(.transfer_encoding)
	length_values := request.header.values(.content_length)
	// RFC 9112 6.3: a message with both Transfer-Encoding and Content-Length
	// has an ambiguous body length, which enables request smuggling.
	if transfer_encoding_values.len > 0 && length_values.len > 0 {
		return RequestFramingError{}
	}
	if transfer_encoding_values.len > 0 && request.version == .v1_0 {
		// RFC 9112 6.1: a recipient of an HTTP/1.0 message with Transfer-Encoding
		// must treat its framing as faulty.
		return RequestFramingError{}
	}
	if transfer_encoding_values.len > 0 {
		// The decoder handles exactly one coding. Reject duplicates and chains.
		if transfer_encoding_values.len != 1
			|| transfer_encoding_values[0].trim(' \t').to_lower() != 'chunked' {
			return RequestFramingError{}
		}
		request.data = read_chunked_request_body(mut reader, max_body_size)!
		return request
	}

	mut body_size := -1
	for value in length_values {
		length := parse_request_content_length(value)!
		if body_size >= 0 && length != body_size {
			return RequestFramingError{}
		}
		body_size = length
	}

	if body_size > 0 {
		if max_body_size > 0 && body_size > max_body_size {
			return RequestBodyLimitError{}
		}
		mut body := []u8{len: body_size}
		mut count := 0
		for count < body.len {
			// A short read, read error or zero-progress read means the peer did
			// not send the declared Content-Length. Delivering the NUL-padded
			// remainder as a complete body would let a handler trust truncated
			// data, so reject the framing and let the server close the conn.
			n := reader.read(mut body[count..]) or { return RequestFramingError{} }
			if n <= 0 {
				return RequestFramingError{}
			}
			count += n
		}
		request.data = body.bytestr()
	}
	return request
}

// max_chunked_request_line_size bounds one chunk-size or trailer line, so a
// peer cannot force unbounded allocation while framing a chunked body.
const max_chunked_request_line_size = 8 * 1024

// max_chunked_request_trailer_size bounds all trailer fields of one chunked
// request, mirroring the request head limit.
const max_chunked_request_trailer_size = 64 * 1024

// chunked_request_read_buffer_size is the fixed buffer used to copy chunk data,
// so a declared chunk size never controls an allocation.
const chunked_request_read_buffer_size = 4096

// read_chunked_request_line reads one CRLF terminated line, rejecting a bare
// LF or a line longer than max_len.
fn read_chunked_request_line(mut reader io.BufferedReader, max_len int) !string {
	mut line := []u8{}
	mut ch := []u8{len: 1}
	for {
		n := reader.read(mut ch) or { return RequestFramingError{} }
		if n <= 0 {
			return RequestFramingError{}
		}
		if ch[0] == `\n` {
			if line.len == 0 || line[line.len - 1] != `\r` {
				return RequestFramingError{}
			}
			line.delete_last()
			return line.bytestr()
		}
		if line.len >= max_len || (line.len > 0 && line.last() == `\r`) {
			return RequestFramingError{}
		}
		line << ch[0]
	}
}

// parse_chunked_request_chunk_size parses one hexadecimal chunk size, ignoring
// chunk extensions, and rejects non-hex digits and integer overflow.
fn parse_chunked_request_chunk_size(line string) !int {
	size_text := if line.contains(';') { line.all_before(';').trim_right(' \t') } else { line }
	if size_text.len == 0 {
		return RequestFramingError{}
	}
	mut size := u64(0)
	for ch in size_text {
		if !ch.is_hex_digit() {
			return RequestFramingError{}
		}
		mut digit := u64(ch - `0`)
		if ch >= `a` {
			digit = u64(ch - `a` + 10)
		} else if ch >= `A` {
			digit = u64(ch - `A` + 10)
		}
		if size > (u64(max_int) - digit) / 16 {
			return RequestFramingError{}
		}
		size = size << 4 | digit
	}
	return int(size)
}

// read_chunked_request_bytes reads exactly `length` bytes into `body`.
fn read_chunked_request_bytes(mut reader io.BufferedReader, length int, mut body strings.Builder) ! {
	mut remaining := length
	buffer_len := if length < chunked_request_read_buffer_size {
		length
	} else {
		chunked_request_read_buffer_size
	}
	mut buffer := []u8{len: buffer_len}
	for remaining > 0 {
		read_length := if remaining < buffer.len { remaining } else { buffer.len }
		n := reader.read(mut buffer[..read_length]) or { return RequestFramingError{} }
		if n <= 0 {
			return RequestFramingError{}
		}
		body.write(buffer[..n]) or { return RequestFramingError{} }
		remaining -= n
	}
}

// read_chunked_request_crlf requires the CRLF that terminates a chunk.
fn read_chunked_request_crlf(mut reader io.BufferedReader) ! {
	mut crlf := []u8{len: 2}
	mut got := 0
	for got < crlf.len {
		n := reader.read(mut crlf[got..]) or { return RequestFramingError{} }
		if n <= 0 {
			return RequestFramingError{}
		}
		got += n
	}
	if crlf[0] != `\r` || crlf[1] != `\n` {
		return RequestFramingError{}
	}
}

// read_chunked_request_body decodes a chunked request body (RFC 9112 7.1).
// `max_body_size` caps the decoded body; 0 means unlimited. Chunk data is
// copied through a fixed buffer, so the declared size never drives allocation.
fn read_chunked_request_body(mut reader io.BufferedReader, max_body_size int) !string {
	mut body := strings.new_builder(1024)
	mut trailer_size := 0
	for {
		size_line := read_chunked_request_line(mut reader, max_chunked_request_line_size)!
		chunk_size := parse_chunked_request_chunk_size(size_line)!
		if chunk_size == 0 {
			for {
				trailer := read_chunked_request_line(mut reader, max_chunked_request_line_size)!
				if trailer == '' {
					return body.str()
				}
				trailer_size += trailer.len + 2
				if trailer_size > max_chunked_request_trailer_size {
					return RequestFramingError{}
				}
			}
		}
		if chunk_size > max_int - body.len || (max_body_size > 0 && chunk_size > max_body_size - body.len) {
			return RequestBodyLimitError{}
		}
		read_chunked_request_bytes(mut reader, chunk_size, mut body)!
		read_chunked_request_crlf(mut reader)!
	}
}

// RequestReadDeadlineSetter is implemented by stream connections that can
// enforce an absolute read deadline.
pub interface RequestReadDeadlineSetter {
mut:
	set_read_deadline(time.Time)
}

// parse_request_head_with_timeout parses an HTTP/1 request head with a total
// deadline. A nonpositive timeout disables the deadline.
pub fn parse_request_head_with_timeout(mut reader io.BufferedReader, mut conn RequestReadDeadlineSetter, read_header_timeout time.Duration) !Request {
	return parse_request_head_with_deadline(mut reader, mut conn, request_head_deadline(read_header_timeout))
}

fn request_head_deadline(read_header_timeout time.Duration) time.Time {
	if read_header_timeout > 0 && read_header_timeout != net.infinite_timeout {
		return time.now().add(read_header_timeout)
	}
	return time.Time{}
}

fn parse_request_head_with_deadline(mut reader io.BufferedReader, mut conn RequestReadDeadlineSetter, deadline time.Time) !Request {
	conn.set_read_deadline(deadline)
	request := parse_request_head(mut reader) or {
		conn.set_read_deadline(time.Time{})
		return err
	}
	conn.set_read_deadline(time.Time{})
	return request
}

// parse_response_content_length parses a response Content-Length field as a
// decimal u64, rejecting empty values, non-digits and values that overflow u64.
// string.u64() saturates on overflow (or returns 0), which would misframe the
// response and leave its real body unread on a pooled keep-alive connection
// (HTTP response desynchronization).
fn parse_response_content_length(value string) !u64 {
	if value.len == 0 {
		return error('http.request: invalid Content-Length: empty value')
	}
	mut size := u64(0)
	for ch in value {
		if ch < `0` || ch > `9` {
			return error('http.request: invalid Content-Length: ${value}')
		}
		digit := u64(ch - `0`)
		if size > (max_u64 - digit) / 10 {
			return error('http.request: overflowing Content-Length: ${value}')
		}
		size = size * 10 + digit
	}
	return size
}

// parse_request_content_length rejects signs, invalid characters, and integer overflow.
fn parse_request_content_length(value string) !int {
	trimmed := value.trim(' \t')
	if trimmed.len == 0 {
		return RequestFramingError{}
	}
	mut length := 0
	for ch in trimmed {
		if ch < `0` || ch > `9` {
			return RequestFramingError{}
		}
		digit := int(ch - `0`)
		if length > (max_int - digit) / 10 {
			return RequestFramingError{}
		}
		length = length * 10 + digit
	}
	return length
}

// parse_request_head parses *only* the header of a raw HTTP request into a Request object
pub fn parse_request_head(mut reader io.BufferedReader) !Request {
	return parse_request_head_with_limit(mut reader, default_max_http1_request_head_size)
}

fn read_request_head_line_with_limit(mut reader io.BufferedReader, head_bytes int, max_head_size int) !string {
	remaining := max_head_size - head_bytes
	if remaining < 2 {
		return RequestHeaderLimitError{}
	}
	max_line_len := if remaining > 2 { remaining - 2 } else { 1 }
	line := reader.read_line(max_len: max_line_len) or {
		if err is io.ReadLineLimitError {
			return RequestHeaderLimitError{}
		}
		return err
	}
	if line.len + 2 > remaining {
		return RequestHeaderLimitError{}
	}
	return line
}

fn parse_request_head_with_limit(mut reader io.BufferedReader, max_head_size int) !Request {
	if max_head_size <= 0 {
		return error('max_head_size must be a positive number of bytes')
	}
	mut head_bytes := 0
	// request line
	mut line := read_request_head_line_with_limit(mut reader, head_bytes, max_head_size)!
	head_bytes += line.len + 2
	method, target, version := parse_request_line(line)!

	// headers
	mut header := new_header()
	line = read_request_head_line_with_limit(mut reader, head_bytes, max_head_size)!
	head_bytes += line.len + 2
	for line != '' {
		// key, value := parse_header(line)!
		mut pos := parse_header_fast(line)!
		key := line[..pos]
		for pos < line.len - 1 && line[pos + 1].is_space() {
			// Skip space or tab in value name
			pos++
		}
		value := if pos + 1 < line.len { line[pos + 1..] } else { '' }
		// Preserve present empty fields; signature verification distinguishes
		// an empty field value from a missing field.
		header.add_custom(key, value)!
		line = read_request_head_line_with_limit(mut reader, head_bytes, max_head_size)!
		head_bytes += line.len + 2
	}
	// header.coerce(canonicalize: true)

	mut request_cookies := map[string]string{}
	for _, cookie in read_cookies(header, '') {
		request_cookies[cookie.name] = cookie.value
	}

	return Request{
		method:  method
		url:     target.str()
		header:  header
		host:    (header.get(.host) or { '' }).clone()
		version: version
		cookies: request_cookies
	}
}

// parse_request_head parses *only* the header of a raw HTTP request into a Request object
pub fn parse_request_head_str(s string) !Request {
	pos0 := s.index_('\n')
	if pos0 == -1 {
		return error('malformed request: no request line found')
	}
	mut head_bytes := pos0 + 1
	if head_bytes > default_max_http1_request_head_size {
		return RequestHeaderLimitError{}
	}
	line0 := s[..pos0].trim_space()
	method, target, version := parse_request_line_fast(line0)!

	// headers
	mut header := new_header()
	mut line_start := pos0 + 1
	for line_start < s.len {
		mut line_end := s.index_after_('\n', line_start)
		if line_end == -1 {
			line_end = s.len
		}
		head_bytes += line_end + 1 - line_start
		if head_bytes > default_max_http1_request_head_size {
			return RequestHeaderLimitError{}
		}
		mut line := s[line_start..line_end]
		if line.len > 0 && line[line.len - 1] == `\r` {
			line = line[..line.len - 1]
		}
		// IMPORTANT: HTTP headers end at the first empty line.
		// If we hit this, we are now at the body, so we stop parsing headers.
		if line == '' {
			break
		}
		mut pos := parse_header_fast(line) or {
			line_start = line_end + 1
			continue
		}
		key := line[..pos]

		// Skip space or tab after the colon
		mut val_start := pos + 1
		for val_start < line.len && line[val_start].is_space() {
			val_start++
		}

		value := if val_start < line.len { line[val_start..] } else { '' }
		header.add_custom(key, value)!
		line_start = line_end + 1
	}

	mut request_cookies := map[string]string{}
	for _, cookie in read_cookies(header, '') {
		request_cookies[cookie.name] = cookie.value
	}

	return Request{
		method:  method
		url:     target
		header:  header
		host:    (header.get(.host) or { '' }).clone()
		version: version
		cookies: request_cookies
	}
}

fn parse_request_line_fast(line string) !(Method, string, Version) {
	space1 := line.index_u8(` `)
	if space1 <= 0 {
		return error('bad request header')
	}
	space2_rel := line.index_after_(' ', space1 + 1)
	if space2_rel == -1 || space2_rel == space1 + 1 || space2_rel >= line.len - 1 {
		return error('bad request header')
	}
	method := method_from_str(line[..space1])
	version := version_from_str(line[space2_rel + 1..])
	if version == .unknown {
		return error('unsupported version')
	}
	$if ownership ? {
		// `line` is consumed, so the returned view must own an independent copy.
		return method, line[space1 + 1..space2_rel].clone(), version
	}
	return method, line[space1 + 1..space2_rel], version
}

const headers_body_boundary = '\r\n\r\n'

// parse_request_str parses a raw HTTP request and decodes chunked transfer framing.
pub fn parse_request_str(s string) !Request {
	mut request := parse_request_head_str(s)!
	body_pos := s.index_(headers_body_boundary)
	if body_pos != -1 {
		mut body := s[body_pos + headers_body_boundary.len..]
		if has_header_token(request.header.get(.transfer_encoding) or { '' }, 'chunked') {
			body = chunked.decode(body)!
		}
		request.data = body
	}
	return request
}

fn parse_request_line(line string) !(Method, urllib.URL, Version) {
	// println('S=${s}')
	words := line.split(' ')
	// println('words=')
	// println(words)
	if words.len != 3 {
		return error('bad request header')
	}
	method_str, target_str, version_str := words[0], words[1], words[2]

	/*
	space1, space2 := fast_request_words(line)
	// if words.len != 3 {
	if space1 == 0 || space2 == 0 {
		return error('malformed request line')
	}
	method_str := s.substr_unsafe(0, space1)
	target_str := s.substr_unsafe(space1 + 1, space2)
	version_str := s.substr_unsafe(space2 + 1, s.len)
	*/
	// println('${method_str}!${target_str}!${version_str}')
	// method := method_from_str(words[0])
	// target := urllib.parse(words[1])!
	// version := version_from_str(words[2])
	method := method_from_str(method_str)
	target := urllib.parse_request_uri(target_str)!
	// println('before version_str="${version_str}"')
	version := version_from_str(version_str)
	// println('VERSION="${version}"')
	if version == .unknown {
		return error('unsupported version')
	}
	return method, target, version
}

// parse_form decodes URL-encoded key=value&key=value forms without detecting JSON bodies.
//
// FIXME: Some servers can require the
// parameter in a specific order.
//
// a possible solution is to use the a list of QueryValue
pub fn parse_form(body string) map[string]string {
	mut form := map[string]string{}

	words := body.split('&')

	for word in words {
		kv := word.split_nth('=', 2)
		if kv.len != 2 {
			continue
		}
		key := urllib.query_unescape(kv[0]) or { continue }
		val := urllib.query_unescape(kv[1]) or { continue }
		form[key] = val
	}
	return form
	// }
	// todo: parse form-data by application type; a JSON body is a caller concern
	// ...
}

pub struct FileData {
pub:
	filename     string
	content_type string
	data         string
}

// safe_filename extracts a safe bare file name from a multipart `filename`
// value: only the final path component (after the last `/` or `\`) is kept,
// and empty, `.`, `..`, or NUL-containing results are rejected. Use it before
// trusting an uploaded file name for storage, and still validate the result
// against the directory you write to. Rule ported from Tuntii/viltrum.
pub fn safe_filename(name string) !string {
	base := name.all_after_last('/').all_after_last('\\')
	if base == '' || base == '.' || base == '..' || base.contains('\0') {
		return error('unsafe file name: ${name}')
	}
	return base
}

pub struct UnexpectedExtraAttributeError {
	Error
pub:
	attributes []string
}

pub fn (err UnexpectedExtraAttributeError) msg() string {
	return 'Encountered unexpected extra attributes: ${err.attributes}'
}

pub struct MultiplePathAttributesError {
	Error
}

pub fn (err MultiplePathAttributesError) msg() string {
	return 'Expected at most one path attribute'
}

// multipart_form_body converts form and file data into a multipart/form
// HTTP request body. It is the inverse of parse_multipart_form. Returns
// (body, boundary).
// Note: Form keys should not contain quotes
fn multipart_form_body(form map[string]string, files map[string][]FileData) (string, string) {
	rboundary := rand.ulid()
	mut sb := strings.new_builder(1024)
	for name, value in form {
		sb.write_string('\r\n--')
		sb.write_string(rboundary)
		sb.write_string('\r\nContent-Disposition: form-data; name="')
		sb.write_string(name)
		sb.write_string('"\r\n\r\n')
		sb.write_string(value)
	}
	for name, fs in files {
		for f in fs {
			sb.write_string('\r\n--')
			sb.write_string(rboundary)
			sb.write_string('\r\nContent-Disposition: form-data; name="')
			sb.write_string(name)
			sb.write_string('"; filename="')
			sb.write_string(f.filename)
			sb.write_string('"\r\nContent-Type: ')
			sb.write_string(f.content_type)
			sb.write_string('\r\n\r\n')
			sb.write_string(f.data)
		}
	}
	sb.write_string('\r\n--')
	sb.write_string(rboundary)
	sb.write_string('--')
	return sb.str(), rboundary
}

// parse_multipart_form parses an http request body, given a boundary string.
// Quoted field names and filenames may contain semicolons and escaped quotes.
// For more details about multipart forms, see:
// - https://datatracker.ietf.org/doc/html/rfc2183
// - https://datatracker.ietf.org/doc/html/rfc2388
// - https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Content-Disposition
pub fn parse_multipart_form(body string, boundary string) (map[string]string, map[string][]FileData) {
	// dump(body)
	// dump(boundary)
	mut form := map[string]string{}
	mut files := map[string][]FileData{}
	if body.len == 0 || boundary.len == 0 || boundary.len > body.len {
		return form, files
	}
	mut field_start := body.index_after_(boundary, 0)
	if field_start == -1 {
		return form, files
	}
	field_start += boundary.len
	// Only CRLF `--` boundary ends a part; the bare boundary text may occur inside one.
	delimiter := '\r\n--' + boundary
	for {
		if field_start > body.len - boundary.len {
			break
		}
		delimiter_start := body.index_after_(delimiter, field_start)
		if delimiter_start == -1 {
			break
		}
		part_start := field_start
		// the data of a part ends before the CRLF of the next delimiter
		data_end := delimiter_start
		field_start = delimiter_start + delimiter.len
		// The headers of a part can come in any order, and all but Content-Disposition are
		// optional. They start after the boundary line, and end with an empty line.
		mut disposition_value := ''
		// a part without a Content-Type is text/plain, see RFC 7578, section 4.4
		mut content_type := 'text/plain'
		mut data_start := -1
		mut line_start := body.index_after_('\n', part_start) + 1
		for line_start > 0 && line_start <= data_end {
			line_end := body.index_after_('\n', line_start)
			if line_end == -1 || line_end > data_end {
				break
			}
			line := body[line_start..line_end]
			line_start = line_end + 1
			// the line that ends the headers should be empty, but accept one with only spaces
			if line.trim_space() == '' {
				data_start = line_start
				break
			}
			colon := line.index_u8(`:`)
			if colon == -1 {
				continue
			}
			match line[..colon].trim_space().to_lower() {
				'content-disposition' { disposition_value = line[colon + 1..] }
				'content-type' { content_type = line[colon + 1..].trim_space() }
				else {}
			}
		}
		if data_start == -1 {
			continue
		}
		// when Content-Disposition is repeated, the last one wins
		disposition := parse_disposition(disposition_value.trim_space())
		// Grab everything between the double quotes
		name := disposition['name'] or { continue }
		data := body[data_start..data_end]
		// Parse files
		// TODO: handle `filename*`, see https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Content-Disposition
		if filename := disposition['filename'] {
			if name !in files {
				files[name] = []FileData{}
			}
			files[name] << FileData{
				filename:     filename
				content_type: content_type
				data:         data
			}
			continue
		}
		form[name] = data
	}
	// dump(form)
	return form, files
}

// parse_disposition parses the Content-Disposition header of a multipart form.
// Returns a map of the key="value" pairs
// Example: assert parse_disposition('Content-Disposition: form-data; name="a"; filename="b"') == {'name': 'a', 'filename': 'b'}
fn parse_disposition(line string) map[string]string {
	mut data := map[string]string{}
	mut start := 0
	mut quoted := false
	for i := 0; i <= line.len; i++ {
		if i < line.len {
			if quoted && line[i] == `\\` {
				i++
				continue
			}
			if line[i] == `"` { quoted = !quoted }
			if quoted || line[i] != `;` { continue }
		}
		word := line[start..i]
		start = i + 1
		eq := word.index('=') or { continue }
		key := word[..eq].trim_space().to_lower()
		value := word[eq + 1..].trim_space()
		if value.len >= 2 && value[0] == `"` && value[value.len - 1] == `"` {
			mut decoded := strings.new_builder(value.len - 2)
			for j := 1; j < value.len - 1; j++ {
				if value[j] == `\\` && j + 1 < value.len - 1 { j++ }
				decoded.write_u8(value[j])
			}
			data[key] = decoded.str()
		} else {
			data[key] = value
		}
	}
	return data
}

fn is_no_need_retry(err IError) bool {
	return err is TransportUnsafeRetryError || is_no_need_retry_error(err.code())
}

fn is_no_need_retry_error(err_code int) bool {
	return err_code in [
		net.err_port_out_of_range.code(),
		net.err_no_udp_remote.code(),
		net.err_connect_timed_out.code(),
		net.err_tls_certificate_invalid_code,
		net.err_timed_out_code,
		progress_callback_error_code,
		response_decompression_limit_error_code,
		response_content_encoding_layer_limit_error_code,
	]
}
