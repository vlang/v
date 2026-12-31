module mcp

import json2 as json

// ui_initialize runs the 2025-11-25 handshake and returns its result.
fn ui_initialize(mut server Server) !InitializeResult {
	init_request := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'ui-test'
				version: '0.0.1'
			}
		})
	}
	dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!.decode_result[InitializeResult]()!
}

// ui_discover_2026 calls `server/discover` on the 2026-07-28 stateless path.
fn ui_discover_2026(mut server Server, id int) !Response {
	request := Request{
		id:     encode_id(id)
		method: 'server/discover'
		params: '{"_meta":{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
			'"io.modelcontextprotocol/clientCapabilities":{}}}'
	}
	dispatch := server.dispatch_message(request.encode(), stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!
}

// ui_serve_demo registers one UI view served from memory.
fn ui_serve_demo(mut server Server) ! {
	server.add_ui_resource(Resource{
		uri:         'ui://weather-server/dashboard-template'
		name:        'weather_dashboard'
		description: 'Interactive weather dashboard view'
	}, UiResourceMeta{
		csp:            UiCsp{
			connect_domains:  ['https://api.openweathermap.org']
			resource_domains: ['https://cdn.jsdelivr.net']
		}
		prefers_border: true
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ui_html_result(uri, '<!DOCTYPE html><html><body>dashboard</body></html>',
			UiResourceMeta{
				csp: UiCsp{
					connect_domains: ['https://api.openweathermap.org']
				}
			})
	})!
}

fn test_ui_tool_metadata_matches_spec() {
	mut tool := Tool{
		name:         'get_weather'
		description:  'Get current weather for a location'
		input_schema: '{"type":"object","properties":{"location":{"type":"string"}}}'
	}
	tool.attach_ui_meta(UiToolMeta{
		resource_uri: 'ui://weather-server/dashboard-template'
		visibility:   [ui_visibility_model, ui_visibility_app]
	})
	encoded := encode_tool(tool)
	assert encoded == '{"name":"get_weather",' +
		'"inputSchema":{"type":"object","properties":{"location":{"type":"string"}}},' +
		'"description":"Get current weather for a location",' +
		'"_meta":{"ui":{"resourceUri":"ui://weather-server/dashboard-template","visibility":["model","app"]}}}'
	decoded := json.decode_standard[Tool](encoded)!
	assert decoded.meta ==
		'{"ui":{"resourceUri":"ui://weather-server/dashboard-template","visibility":["model","app"]}}'
}

fn test_ui_app_only_tool_metadata_matches_spec() {
	mut tool := Tool{
		name:         'refresh_dashboard'
		description:  'Refresh dashboard data'
		input_schema: '{"type":"object"}'
	}
	tool.attach_ui_meta(UiToolMeta{
		resource_uri: 'ui://weather-server/dashboard-template'
		visibility:   [ui_visibility_app]
	})
	encoded := encode_tool(tool)
	assert encoded.contains('"_meta":{"ui":{"resourceUri":"ui://weather-server/dashboard-template","visibility":["app"]}}')
}

fn test_ui_tool_meta_keeps_other_meta_members() {
	mut tool := Tool{
		name: 'annotated'
		meta: '{"traceId":"abc"}'
	}
	tool.attach_ui_meta(new_ui_tool_meta('ui://demo/view'))
	assert tool.meta == '{"traceId":"abc","ui":{"resourceUri":"ui://demo/view","visibility":["model","app"]}}'
}

fn test_ui_metadata_replaces_only_the_top_level_ui_member() {
	mut tool := Tool{
		name: 'annotated'
		meta: '{"trace":{"ui":true}}'
	}
	tool.attach_ui_meta(new_ui_tool_meta('ui://demo/old'))
	tool.attach_ui_meta(new_ui_tool_meta('ui://demo/new'))
	assert tool.meta == '{"trace":{"ui":true},"ui":{"resourceUri":"ui://demo/new","visibility":["model","app"]}}'
	mut view := Resource{
		uri:  'ui://demo/new'
		name: 'view'
		meta: '{"ui":{"prefersBorder":true},"traceId":"abc"}'
	}
	view.attach_ui_meta(UiResourceMeta{ prefers_border: false })
	assert view.meta == '{"traceId":"abc","ui":{"prefersBorder":false}}'
	assert encode_resource_meta(view).contains('"_meta":${view.meta}')
}

fn test_ui_resource_uri_reads_current_and_deprecated_forms() {
	current := Tool{
		name: 'current'
		meta: '{"ui":{"resourceUri":"ui://demo/current"}}'
	}
	assert current.ui_resource_uri() or { '' } == 'ui://demo/current'

	deprecated := Tool{
		name: 'deprecated'
		meta: '{"ui/resourceUri":"ui://demo/deprecated"}'
	}
	assert deprecated.ui_resource_uri() or { '' } == 'ui://demo/deprecated'

	assert Tool{
		name: 'none'
	}.ui_resource_uri() == none
}

fn test_ui_resource_metadata_matches_spec() {
	mut view := Resource{
		uri:         'ui://weather-server/dashboard-template'
		name:        'weather_dashboard'
		description: 'Interactive weather dashboard view'
	}
	view.attach_ui_meta(UiResourceMeta{
		csp:            UiCsp{
			connect_domains:  ['https://api.openweathermap.org']
			resource_domains: ['https://cdn.jsdelivr.net']
		}
		prefers_border: true
	})
	encoded := json.encode(view)
	assert encoded.contains('"_meta":{"ui":{"csp":{"connectDomains":["https://api.openweathermap.org"],' +
		'"resourceDomains":["https://cdn.jsdelivr.net"]},"prefersBorder":true}}')
	decoded := json.decode_standard[Resource](encoded)!
	assert decoded.meta.contains('"prefersBorder":true')
}

fn test_ui_resource_metadata_encodes_every_csp_directive() {
	meta := UiResourceMeta{
		csp:            UiCsp{
			connect_domains:  ['https://api.example.com']
			resource_domains: ['https://*.cloudflare.com']
			frame_domains:    ['https://www.youtube.com']
			base_uri_domains: ['https://cdn.example.com']
		}
		domain:         'www-example-com.oaiusercontent.com'
		prefers_border: false
	}
	encoded := ui_resource_meta_json(meta)
	assert encoded == '{"ui":{"csp":{"connectDomains":["https://api.example.com"],' +
		'"resourceDomains":["https://*.cloudflare.com"],"frameDomains":["https://www.youtube.com"],' +
		'"baseUriDomains":["https://cdn.example.com"]},' +
		'"domain":"www-example-com.oaiusercontent.com","prefersBorder":false}}'
}

fn test_ui_permissions_encode_empty_objects() {
	meta := UiResourceMeta{
		permissions: UiPermissions{
			camera:          EmptyObject{}
			microphone:      EmptyObject{}
			geolocation:     EmptyObject{}
			clipboard_write: EmptyObject{}
		}
	}
	assert json.encode(meta) ==
		'{"permissions":{"camera":{},"microphone":{},"geolocation":{},"clipboardWrite":{}}}'
}

fn test_ui_html_result_carries_metadata() {
	result := ui_html_result('ui://demo/view', '<html></html>', UiResourceMeta{
		csp: UiCsp{
			connect_domains: ['https://api.example.com']
		}
	})
	assert result.contents.len == 1
	assert result.contents[0].uri == 'ui://demo/view'
	assert result.contents[0].mime_type == ui_resource_mime_type
	assert result.contents[0].text == '<html></html>'
	assert result.contents[0].meta == '{"ui":{"csp":{"connectDomains":["https://api.example.com"]}}}'
	assert result.contents[0].to_json().contains('"_meta":${result.contents[0].meta}')
	no_meta := ui_html_result('ui://demo/view', '<html></html>', UiResourceMeta{})
	assert no_meta.contents[0].meta == ''
	assert !no_meta.contents[0].to_json().contains('"_meta"')
}

fn test_ui_capability_advertised_on_2025_11_25() {
	mut server := new_server(name: 'ui-server', version: '1.0.0', enable_ui: true)
	init_result := ui_initialize(mut server)!
	assert init_result.capabilities.contains('"extensions":{"io.modelcontextprotocol/ui":{}}')
	assert init_result.capabilities.contains('"resources":{"listChanged":true,"subscribe":true}')
}

fn test_ui_capability_advertised_in_2026_discover() {
	mut server := new_server(name: 'ui-server', version: '1.0.0', enable_ui: true)
	discover := ui_discover_2026(mut server, 2)!
	assert discover.error.code == 0
	assert discover.result.contains('"extensions":{"io.modelcontextprotocol/ui":{}}')
}

fn test_ui_capability_absent_when_disabled() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	init_result := ui_initialize(mut server)!
	assert !init_result.capabilities.contains(ui_extension)
}

fn test_ui_and_skills_extensions_share_one_object() {
	mut server := new_server(name: 'both', version: '1.0.0', enable_skills: true, enable_ui: true)
	capabilities := server.capabilities_json(protocol_version_2026_07_28)
	assert capabilities.contains('"extensions":{"io.modelcontextprotocol/skills":{},' +
		'"io.modelcontextprotocol/ui":{}}')
	assert capabilities.count('"extensions"') == 1
}

fn test_ui_and_tasks_share_extensions_only_on_the_modern_revision() {
	server := new_server(name: 'both', version: '1.0.0', enable_tasks: true, enable_ui: true)
	modern := server.capabilities_json(protocol_version_2026_07_28)
	assert modern.count('"extensions"') == 1
	assert modern.contains('"${tasks_extension}":{}')
	assert modern.contains('"${ui_extension}":{}')
	legacy := server.capabilities_json(protocol_version_2025_11_25)
	assert legacy.contains('"${ui_extension}":{}')
	assert !legacy.contains(tasks_extension)
}

fn test_ui_server_lists_tool_and_resource_metadata() {
	mut server := new_server(name: 'ui-server', version: '1.0.0', enable_ui: true)
	ui_serve_demo(mut server)!
	mut tool := Tool{
		name:         'get_weather'
		input_schema: '{"type":"object"}'
	}
	tool.attach_ui_meta(new_ui_tool_meta('ui://weather-server/dashboard-template'))
	server.add_tool(tool, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('sunny')
	})!
	ui_initialize(mut server)!

	tools_dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	tools_result := decode_response(tools_dispatch.response)!.decode_result[ListToolsResult]()!
	assert tools_result.tools.len == 1
	assert tools_result.tools[0].meta.contains('"ui":{"resourceUri":"ui://weather-server/dashboard-template","visibility":["model","app"]}')

	resources_dispatch := server.dispatch_message(new_request(3, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	resources_result := decode_response(resources_dispatch.response)!.decode_result[ListResourcesResult]()!
	assert resources_result.resources.len == 1
	assert resources_result.resources[0].uri == 'ui://weather-server/dashboard-template'
	assert resources_result.resources[0].mime_type == ui_resource_mime_type
	assert resources_result.resources[0].meta.contains('"prefersBorder":true')
}

fn test_ui_resource_read_serves_html_and_meta() {
	mut server := new_server(name: 'ui-server', version: '1.0.0', enable_ui: true)
	ui_serve_demo(mut server)!
	ui_initialize(mut server)!
	dispatch := server.dispatch_message(new_request(2, 'resources/read', ReadResourceParams{
		uri: 'ui://weather-server/dashboard-template'
	}).encode(), stdio_session_id, .stdio)!
	result := decode_response(dispatch.response)!.decode_result[ReadResourceResult]()!
	assert result.contents.len == 1
	assert result.contents[0].mime_type == ui_resource_mime_type
	assert result.contents[0].text == '<!DOCTYPE html><html><body>dashboard</body></html>'
	assert result.contents[0].meta == '{"ui":{"csp":{"connectDomains":["https://api.openweathermap.org"]}}}'
}

fn test_add_ui_resource_rejects_non_ui_scheme() {
	mut server := new_server(name: 'ui-server', version: '1.0.0', enable_ui: true)
	mut rejected := false
	server.add_ui_resource(Resource{
		uri:  'res://not-a-view'
		name: 'not a view'
	}, UiResourceMeta{}, fn (_ Context, uri string) !ReadResourceResult {
		return ui_html_result(uri, '', UiResourceMeta{})
	}) or { rejected = true }
	assert rejected
}

fn test_ui_initialize_messages_round_trip() {
	params := UiInitializeParams{
		protocol_version: '2026-01-26'
		app_capabilities: UiAppCapabilities{
			experimental:            EmptyObject{}
			tools:                   UiAppTools{
				list_changed: true
			}
			available_display_modes: [ui_display_mode_inline, ui_display_mode_fullscreen,
				ui_display_mode_pip]
		}
		app_info:         Implementation{
			name:    'ui-view'
			version: '1.0.0'
		}
	}
	encoded := json.encode(params)
	assert encoded.contains('"protocolVersion":"2026-01-26"')
	assert encoded.contains('"appCapabilities":{"experimental":{},"tools":{"listChanged":true},' +
		'"availableDisplayModes":["inline","fullscreen","pip"]}')
	decoded := json.decode_standard[UiInitializeParams](encoded)!
	assert decoded.protocol_version == '2026-01-26'
	assert decoded.app_capabilities.available_display_modes.len == 3

	result := UiInitializeResult{
		protocol_version:  '2026-01-26'
		host_capabilities: UiHostCapabilities{
			open_links:   EmptyObject{}
			server_tools: UiAppTools{
				list_changed: true
			}
			logging:      EmptyObject{}
		}
		host_info:         Implementation{
			name:    'host'
			version: '1.0.0'
		}
		host_context:      UiHostContext{
			tool_info: UiToolInfo{
				id:   encode_id(7)
				tool: Tool{
					name: 'get_weather'
				}
			}
			theme:     'dark'
			styles:    UiStyles{
				variables: {
					'--color-text-primary': '#fafafa'
				}
			}
		}
	}
	encoded_result := json.encode(result)
	assert encoded_result.contains('"hostCapabilities":{"openLinks":{},"serverTools":{"listChanged":true},"logging":{}}')
	assert encoded_result.contains('"hostContext":{"toolInfo":{"id":7,"tool":{"name":"get_weather"')
	assert encoded_result.contains('"theme":"dark"')
	assert encoded_result.contains('"styles":{"variables":{"--color-text-primary":"#fafafa"}}')
	decoded_result := json.decode_standard[UiInitializeResult](encoded_result)!
	assert decoded_result.host_context.theme == 'dark'
	tool_info := decoded_result.host_context.tool_info or { UiToolInfo{} }
	assert tool_info.id == '7'
}

fn test_ui_message_payloads_round_trip() {
	message := UiMessageParams{
		role:    'user'
		content: '{"type":"text","text":"show me the forecast"}'
	}
	encoded_message := json.encode(message)
	assert encoded_message ==
		'{"role":"user","content":{"type":"text","text":"show me the forecast"}}'

	link := json.encode(UiOpenLinkParams{
		url: 'https://example.com'
	})
	assert link == '{"url":"https://example.com"}'

	mode := json.decode_standard[UiRequestDisplayModeResult]('{"mode":"fullscreen"}')!
	assert mode.mode == ui_display_mode_fullscreen

	context := UiUpdateModelContextParams{
		content:            '[{"type":"text","text":"weather is sunny"}]'
		structured_content: '{"temperature":72}'
	}
	assert json.encode(context) ==
		'{"content":[{"type":"text","text":"weather is sunny"}],"structuredContent":{"temperature":72}}'
}

fn test_ui_notification_payloads_round_trip() {
	input := UiToolInputParams{
		arguments: '{"location":"San Francisco"}'
	}
	assert json.encode(input) == '{"arguments":{"location":"San Francisco"}}'

	cancelled := json.decode_standard[UiToolCancelledParams]('{"reason":"user cancelled"}')!
	assert cancelled.reason == 'user cancelled'

	size := json.encode(UiSizeChangedParams{
		width:  320.0
		height: 240.0
	})
	assert size == '{"width":320,"height":240}'

	ready := UiSandboxResourceReadyParams{
		html:        '<html></html>'
		sandbox:     'allow-scripts allow-same-origin'
		csp:         UiCsp{
			connect_domains: ['https://api.example.com']
		}
		permissions: UiPermissions{
			camera: EmptyObject{}
		}
	}
	assert json.encode(ready) == '{"html":"<html></html>","sandbox":"allow-scripts allow-same-origin",' +
		'"csp":{"connectDomains":["https://api.example.com"]},"permissions":{"camera":{}}}'

	changed := UiHostContext{
		theme:        'light'
		display_mode: ui_display_mode_inline
	}
	assert json.encode(changed) == '{"theme":"light","displayMode":"inline"}'
}

fn test_ui_client_capabilities_decode() {
	capabilities := json.decode_standard[UiClientCapabilities]('{"mimeTypes":["text/html;profile=mcp-app"]}')!
	assert capabilities.mime_types == [ui_resource_mime_type]
}

fn test_ui_capability_reads_client_extensions() {
	ctx := Context{
		client_capabilities: '{"extensions":{"io.modelcontextprotocol/ui":{"mimeTypes":["text/html;profile=mcp-app"]}}}'
	}
	capability := ctx.ui_capability() or { panic('ui capability must be declared') }
	assert capability.mime_types == [ui_resource_mime_type]

	assert Context{}.ui_capability() == none
}
