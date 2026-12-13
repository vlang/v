module mcp

// uri_matches_template is the gate between an arbitrary read URI and a
// template's handler, so its segment rules are tested directly.
fn test_uri_matches_template() {
	assert uri_matches_template('file://{+path}', 'file:///tmp/a/b.txt')
	assert uri_matches_template('v://help/{topic}', 'v://help/test')
	assert !uri_matches_template('v://help/{topic}', 'v://help/a/b')
	assert !uri_matches_template('v://help/{topic}', 'v://help/')
	assert !uri_matches_template('file://{+path}', 'other://x')
	assert uri_matches_template('no expressions', 'no expressions')
	assert !uri_matches_template('no expressions', 'no expression')
}

// A resource created after registration is not in `resources/list`, but the
// template handler still serves it.
fn test_template_handler_serves_unlisted_resources() {
	mut server := new_server(name: 'template-server', version: '1.0.0')
	server.add_resource_template_handler(ResourceTemplate{
		uri_template: 'file://{+path}'
		name:         'files'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'read ${uri}'
				},
			]
		}
	})!
	init := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'template-test'
				version: '0.0.1'
			}
		})
	}
	server.dispatch_message(init.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message(new_request(2, 'resources/read', ReadResourceParams{
		uri: 'file:///tmp/created-after-registration.txt'
	}).encode(), stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == 0
	result := response.decode_result[ReadResourceResult]()!
	assert result.contents[0].text == 'read file:///tmp/created-after-registration.txt'
}

fn test_adjacent_template_variables() {
	assert uri_matches_template('{a}{b}.txt', 'ab.txt')
	assert !uri_matches_template('{a}{b}.txt', 'a.txt')
	assert !uri_matches_template('{a}{b}.txt', 'a/b.txt')
	assert !uri_matches_template('{x}'.repeat(24) + '!', 'a'.repeat(128))
}
