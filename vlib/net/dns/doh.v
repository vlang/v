module dns

import net.http
import time

// RFC 8484 section 6 limits application/dns-message to 65535 bytes.
const max_doh_message_size = 65535

// default_doh_url is the DoH endpoint used by HttpsTransport when its `url`
// field is not set.
pub const default_doh_url = 'https://dns.google/dns-query'

// HttpsTransport is a Transport that sends DNS queries over DNS-over-HTTPS
// (RFC 8484): each query is an HTTP POST whose body is the raw DNS message,
// sent with the `application/dns-message` content type.
//
// DoH has no UDP or TCP framing of its own, so exchange_udp and exchange_tcp
// do the same thing. The `server` argument of those methods is the DoH
// endpoint URL when it starts with `http://` or `https://`; otherwise `url`
// is used.
//
// Redirects are not followed: a 3xx response is rejected like any other
// non-200 response, so a server cannot silently move the query elsewhere.
// Only responses labeled application/dns-message are accepted.
pub struct HttpsTransport {
pub:
	// url is the DoH endpoint used when the server argument is not a URL.
	url string = default_doh_url
}

// exchange_udp sends `query` to the DoH endpoint `server` (or `t.url` when
// `server` is not an http:// or https:// URL) and returns the response body.
// `timeout` bounds the HTTP request.
pub fn (mut t HttpsTransport) exchange_udp(server string, query []u8, timeout time.Duration) ![]u8 {
	return t.exchange(server, query, timeout)
}

// exchange_tcp is exchange_udp: DNS-over-HTTPS carries the message in an HTTP
// body, so there is no two-byte TCP length prefix and no truncated response to
// retry.
pub fn (mut t HttpsTransport) exchange_tcp(server string, query []u8, timeout time.Duration) ![]u8 {
	return t.exchange(server, query, timeout)
}

// exchange POSTs the raw DNS message to the endpoint, and returns the body of
// a 200 response. The resolver validates the transaction id and question of
// the message; an empty body is rejected here.
fn (mut t HttpsTransport) exchange(server string, query []u8, timeout time.Duration) ![]u8 {
	endpoint := if server.starts_with('http://') || server.starts_with('https://') {
		server
	} else {
		t.url
	}
	if endpoint.len == 0 {
		return error('net.dns: no DoH server URL configured')
	}
	if query.len > max_doh_message_size {
		return error('net.dns: DoH query too large')
	}
	mut header := http.new_header(key: .content_type, value: 'application/dns-message')
	header.add(.accept, 'application/dns-message')
	res := http.fetch(
		method:             .post
		url:                endpoint
		header:             header
		data:               query.bytestr()
		read_timeout:       i64(timeout)
		write_timeout:      i64(timeout)
		allow_redirect:     false
		stop_copying_limit: max_doh_message_size + 1
	)!
	if res.status_code != 200 {
		return error('net.dns: DoH server ${endpoint} answered HTTP ${res.status_code}')
	}
	if res.body.len == 0 {
		return error('net.dns: DoH server ${endpoint} returned an empty body')
	}
	if res.body.len > max_doh_message_size {
		return error('net.dns: DoH response too large')
	}
	types := res.header.values(.content_type)
	if types.len != 1 || types[0].all_before(';').trim_space().to_lower() != 'application/dns-message' {
		return error('net.dns: expected an application/dns-message response from ${endpoint}')
	}
	return res.body.bytes()
}
