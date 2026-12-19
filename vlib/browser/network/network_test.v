module network

fn test_url_scheme() {
	assert url_scheme('https://example.com/x') == 'https'
	assert url_scheme('ws://example.com') == 'ws'
	assert url_scheme('WSS://example.com') == 'wss'
	assert url_scheme('example.com') == ''
	assert url_scheme('1bad://x') == '1bad'
	assert url_scheme('bad scheme://x') == ''
}

fn test_url_kind() {
	assert is_http_url('https://example.com')
	assert !is_http_url('ws://example.com')
	assert is_websocket_url('wss://example.com')
	assert !is_websocket_url('https://example.com')
}
