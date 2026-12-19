module network

// url_scheme returns the scheme of an absolute URL, or an empty string.
pub fn url_scheme(url string) string {
	idx := url.index(':') or { return '' }
	if idx == 0 {
		return ''
	}
	scheme := url[..idx].to_lower()
	for c in scheme {
		if !(c >= `a` && c <= `z`) && !(c >= `0` && c <= `9`) && c != `+` && c != `-` && c != `.` {
			return ''
		}
	}
	return scheme
}

// is_http_url reports whether a URL uses http or https.
pub fn is_http_url(url string) bool {
	return url_scheme(url) in ['http', 'https']
}

// is_websocket_url reports whether a URL uses ws or wss.
pub fn is_websocket_url(url string) bool {
	return url_scheme(url) in ['ws', 'wss']
}
