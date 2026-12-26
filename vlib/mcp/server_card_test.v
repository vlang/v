module mcp

import net.http

// Poll local servers every millisecond while keeping the two-second startup
// budget.
const card_test_startup = http.WaitTillRunningParams{
	max_retries:     2000
	retry_period_ms: 1
}

fn sample_card() ServerCard {
	return ServerCard{
		schema:      server_card_schema_url
		name:        'io.vlang/v-mcp'
		version:     '0.5.3'
		description: 'The V compiler as MCP tools and resources.'
		title:       'V language server'
		website_url: 'https://vlang.io'
		remotes:     [
			ServerCardRemote{
				type_:                       'streamable-http'
				url:                         'https://example.com/mcp'
				supported_protocol_versions: [protocol_version_2026_07_28]
			},
		]
	}
}

fn test_server_card_validates_and_encodes() {
	card := sample_card()
	card.validate()!
	encoded := card.encode()
	assert encoded.contains('"$schema":"${server_card_schema_url}"')
	assert encoded.contains('"name":"io.vlang/v-mcp"')
	assert encoded.contains('"type":"streamable-http"')
	assert encoded.contains('"supportedProtocolVersions":["${protocol_version_2026_07_28}"]')
}

fn test_server_card_rejects_invalid_documents() {
	valid := sample_card()
	bad_name := ServerCard{
		...valid
		name: 'no-slash'
	}
	mut message := ''
	bad_name.validate() or { message = err.msg() }
	assert message.contains('reverse-DNS'), 'a name without a slash must be rejected'
	long_description := ServerCard{
		...valid
		description: 'x'.repeat(max_server_card_description + 1)
	}
	message = ''
	long_description.validate() or { message = err.msg() }
	assert message.contains('description'), 'an over-long description must be rejected'
	bad_remote := ServerCard{
		...valid
		remotes: [ServerCardRemote{
			type_: 'websocket'
			url:   'https://example.com/mcp'
		}]
	}
	message = ''
	bad_remote.validate() or { message = err.msg() }
	assert message.contains('streamable-http'), 'an unknown remote type must be rejected'
	bad_schema := ServerCard{
		...valid
		schema: 'https://example.com/other.json'
	}
	message = ''
	bad_schema.validate() or { message = err.msg() }
	assert message.contains('$schema'), 'a foreign schema URL must be rejected'
}

fn test_server_card_is_served_over_http() {
	mut server_value := new_server(
		name:    'http-server'
		version: '0.0.1'
	)
	mut server := &server_value
	server.set_server_card(sample_card())!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(card_test_startup)!
	defer {
		server.close()
	}
	addr := server.http_server.addr
	response := http.get('http://${addr}/mcp/server-card')!
	assert response.status_code == 200
	assert response.body.contains('"name":"io.vlang/v-mcp"')
	assert response.header.get_custom('Access-Control-Allow-Origin') or { '' } == '*'
	fetched := fetch_server_card('http://${addr}/mcp')!
	assert fetched.contains('"name":"io.vlang/v-mcp"')
	// The card route is the only extra path: everything else still 404s.
	missing := http.get('http://${addr}/mcp/not-a-card')!
	assert missing.status_code == 404
}

fn test_server_card_paths_and_hosts() {
	assert server_card_url('https://example.com/api%2Fv1/?a=1#f')! == 'https://example.com/api%2Fv1/server-card?a=1#f'
	assert server_card_url('https://example.com/server-card/?a=1')! == 'https://example.com/server-card?a=1'
	assert server_card_url('https://server-card')! == 'https://server-card/server-card'
	for url in ['https://', 'https:///mcp', 'http://:80', 'file:///mcp'] {
		if _ := server_card_url(url) {
			assert false, url
		}
	}
	valid := sample_card()
	unicode_card := ServerCard{
		...valid
		description: '卡'.repeat(max_server_card_description)
	}
	unicode_card.validate()!
	for url in ['https://', 'http://:80', 'https://someone@example.com/mcp', '{missing'] {
		bad := ServerCard{
			...valid
			remotes: [ServerCardRemote{
				type_: 'streamable-http'
				url:   url
			}]
		}
		mut rejected := false
		bad.validate() or { rejected = true }
		assert rejected, url
	}
}

fn test_server_card_requires_opt_in_and_handles_trailing_slashes() {
	root := new_server(http_path: '/')
	assert root.server_card_path() == '/server-card'
	mut server := new_server(http_path: '/api/')
	assert server.server_card_path() == '/api/server-card'
	request := http.Request{
		method: .get
		url:    '/api/server-card/?preview=1'
	}
	assert server.handle_http_request(request).status_code == 404
	server.set_server_card(sample_card())!
	assert server.handle_http_request(request).status_code == 200
	assert server.serve_http_request(request, true).status_code == 200
	assert server.handle_http_request(http.Request{
		method: .post
		url:    '/api/server-card'
	}).status_code == 404
}
