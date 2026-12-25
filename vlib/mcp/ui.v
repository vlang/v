// MCP Apps extension (SEP-1865, specification revision 2026-01-26,
// extension identifier `io.modelcontextprotocol/ui`).
//
// An MCP Apps server links a tool to an interactive view with
// `_meta.ui.resourceUri`, and serves that view as a `ui://` resource whose
// content is HTML. The metadata types and helpers below cover the server side
// (`Tool.attach_ui_meta`, `Resource.attach_ui_meta`, `Server.add_ui_resource`);
// the `ui/*` message types cover the host/view channel that runs beside the
// MCP transport. There are no server-side `ui/*` methods: a server only
// publishes the tool metadata and answers `resources/read` for the view.
module mcp

import json2 as json

// ui_extension is the identifier of the MCP Apps extension, declared in the
// `extensions` map of initialize capabilities.
pub const ui_extension = 'io.modelcontextprotocol/ui'

// ui_resource_mime_type is the MIME type of a UI view's HTML content.
pub const ui_resource_mime_type = 'text/html;profile=mcp-app'

// ui_visibility_model and ui_visibility_app are the values of
// `_meta.ui.visibility`: a tool visible to the model, callable by the app,
// or both.
pub const ui_visibility_model = 'model'
pub const ui_visibility_app = 'app'

// ui_display_mode_* are the display modes a view can support or request.
pub const ui_display_mode_inline = 'inline'
pub const ui_display_mode_fullscreen = 'fullscreen'
pub const ui_display_mode_pip = 'pip'

// ui_method_* name the requests and notifications of the MCP Apps host/view
// channel. Every `ui/notifications/*` entry is a notification; the rest are
// requests (except `ui_method_initialized`, which is a notification as well).
pub const ui_method_initialize = 'ui/initialize'
pub const ui_method_initialized = 'ui/notifications/initialized'
pub const ui_method_message = 'ui/message'
pub const ui_method_open_link = 'ui/open-link'
pub const ui_method_request_display_mode = 'ui/request-display-mode'
pub const ui_method_update_model_context = 'ui/update-model-context'
pub const ui_method_resource_teardown = 'ui/resource-teardown'
pub const ui_method_tool_input = 'ui/notifications/tool-input'
pub const ui_method_tool_input_partial = 'ui/notifications/tool-input-partial'
pub const ui_method_tool_result = 'ui/notifications/tool-result'
pub const ui_method_tool_cancelled = 'ui/notifications/tool-cancelled'
pub const ui_method_host_context_changed = 'ui/notifications/host-context-changed'
pub const ui_method_size_changed = 'ui/notifications/size-changed'
pub const ui_method_sandbox_proxy_ready = 'ui/notifications/sandbox-proxy-ready'
pub const ui_method_sandbox_resource_ready = 'ui/notifications/sandbox-resource-ready'

// ui_core_request_methods are the standard MCP requests a view may send to
// its host.
pub const ui_core_request_methods = ['tools/call', 'tools/list', 'resources/list', 'resources/read']

// ui_core_notification_methods are the standard MCP notifications shared
// between a host and a view.
pub const ui_core_notification_methods = [
	'notifications/message',
	'notifications/tools/list_changed',
	'notifications/resources/list_changed',
]

// UiCsp is the CSP configuration a UI resource declares in
// `_meta.ui.csp`. Each array maps to the CSP directive of the same name;
// an omitted array keeps the restrictive default (no external access).
pub struct UiCsp {
pub:
	// connect_domains are origins for network requests (fetch/XHR/WebSocket),
	// mapped to `connect-src`.
	connect_domains []string @[json: connectDomains; omitempty]
	// resource_domains are origins for static resources (images, scripts,
	// stylesheets, fonts, media).
	resource_domains []string @[json: resourceDomains; omitempty]
	// frame_domains are origins for nested iframes, mapped to `frame-src`.
	frame_domains []string @[json: frameDomains; omitempty]
	// base_uri_domains are allowed base URIs for the document, mapped to
	// `base-uri`.
	base_uri_domains []string @[json: baseUriDomains; omitempty]
}

// UiPermissions lists the browser capabilities a UI resource requests. A
// present member asks for the matching iframe permission policy feature; a
// host may still deny it, so views should feature-detect.
pub struct UiPermissions {
pub:
	camera          ?EmptyObject
	microphone      ?EmptyObject
	geolocation     ?EmptyObject
	clipboard_write ?EmptyObject @[json: clipboardWrite]
}

// UiResourceMeta is the `_meta.ui` metadata of a UI resource: the sandbox
// configuration a host needs before rendering the view.
pub struct UiResourceMeta {
pub:
	csp         ?UiCsp
	permissions ?UiPermissions
	// domain requests a dedicated sandbox origin for the view. Its format is
	// host-defined.
	domain string @[omitempty]
	// prefers_border asks the host for a visible border and background.
	prefers_border ?bool @[json: prefersBorder]
}

// UiToolMeta is the `_meta.ui` metadata of a tool: the view that renders its
// results and who may call it.
pub struct UiToolMeta {
pub:
	// resource_uri is the `ui://` resource that renders this tool's results.
	resource_uri string @[json: resourceUri; omitempty]
	// visibility defaults to `["model","app"]` when omitted.
	visibility []string @[omitempty]
}

// new_ui_tool_meta returns tool metadata for `resource_uri` with the spec's
// default visibility, `["model","app"]`.
pub fn new_ui_tool_meta(resource_uri string) UiToolMeta {
	return UiToolMeta{
		resource_uri: resource_uri
		visibility:   [ui_visibility_model, ui_visibility_app]
	}
}

// ui_tool_meta_envelope is the `_meta` object of a tool as the MCP Apps
// extension reads it, including the deprecated flat `ui/resourceUri` form.
struct UiToolMetaEnvelope {
	ui                      ?UiToolMeta
	deprecated_resource_uri ?string @[json: 'ui/resourceUri']
}

// ui_resource_uri returns the UI resource a tool renders its results with.
// It reads the current `_meta.ui.resourceUri` form and falls back to the
// deprecated flat `_meta["ui/resourceUri"]` one.
pub fn (tool Tool) ui_resource_uri() ?string {
	trimmed := tool.meta.trim_space()
	if trimmed == '' {
		return none
	}
	envelope := json.decode_standard[UiToolMetaEnvelope](trimmed) or { return none }
	if meta := envelope.ui {
		if meta.resource_uri != '' {
			return meta.resource_uri
		}
	}
	if uri := envelope.deprecated_resource_uri {
		if uri != '' {
			return uri
		}
	}
	return none
}

// UiStyleCss carries CSS a host injects into a view, such as `@font-face`
// rules or `@import` statements.
pub struct UiStyleCss {
pub:
	fonts string @[omitempty]
}

// UiStyles is the theming block of a host context.
pub struct UiStyles {
pub:
	// variables maps standardized CSS custom property names (e.g.
	// `--color-text-primary`) to values.
	variables map[string]string @[omitempty]
	css       ?UiStyleCss
}

// UiToolInfo identifies the tool call that instantiated a view.
pub struct UiToolInfo {
pub:
	// id is the JSON-RPC id of the `tools/call` request, as raw JSON.
	id   string @[raw; omitempty]
	tool Tool
}

// UiContainerDimensions is the sizing of the view container. Each axis is
// fixed when its plain field is set, flexible up to a maximum when only its
// `max*` field is set, and unbounded when both are absent.
pub struct UiContainerDimensions {
pub:
	height     ?f64
	max_height ?f64 @[json: maxHeight]
	width      ?f64
	max_width  ?f64 @[json: maxWidth]
}

// UiDeviceCapabilities describes the input capabilities of the device.
pub struct UiDeviceCapabilities {
pub:
	touch ?bool
	hover ?bool
}

// UiSafeAreaInsets are the safe area boundaries in pixels.
pub struct UiSafeAreaInsets {
pub:
	top    f64
	right  f64
	bottom f64
	left   f64
}

// UiHostContext is the context a host hands to a view in `ui/initialize`, and
// partially re-sends in `ui/notifications/host-context-changed`. Every field
// is optional so the same type serves both.
pub struct UiHostContext {
pub:
	// tool_info is the tool call that instantiated the view.
	tool_info               ?UiToolInfo @[json: toolInfo]
	theme                   string      @[omitempty]
	styles                  ?UiStyles
	display_mode            string                 @[json: displayMode; omitempty]
	available_display_modes []string               @[json: availableDisplayModes; omitempty]
	container_dimensions    ?UiContainerDimensions @[json: containerDimensions]
	locale                  string                 @[omitempty]
	time_zone               string                 @[json: timeZone; omitempty]
	user_agent              string                 @[json: userAgent; omitempty]
	platform                string                 @[omitempty]
	device_capabilities     ?UiDeviceCapabilities  @[json: deviceCapabilities]
	safe_area_insets        ?UiSafeAreaInsets      @[json: safeAreaInsets]
}

// UiAppTools declares the tool capabilities of a view.
pub struct UiAppTools {
pub:
	list_changed ?bool @[json: listChanged]
}

// UiAppCapabilities is what a view declares in its `ui/initialize` request.
pub struct UiAppCapabilities {
pub:
	// experimental has a structure that is still to be defined.
	experimental ?EmptyObject
	// tools exposes MCP-style tools the host can call on the view.
	tools ?UiAppTools
	// available_display_modes are the modes the view can render.
	available_display_modes []string @[json: availableDisplayModes; omitempty]
}

// UiSandbox describes the sandbox configuration a host applied to a view.
pub struct UiSandbox {
pub:
	permissions ?UiPermissions
	csp         ?UiCsp
}

// UiHostCapabilities is what a host declares in its `ui/initialize` result.
pub struct UiHostCapabilities {
pub:
	experimental     ?EmptyObject
	open_links       ?EmptyObject @[json: openLinks]
	server_tools     ?UiAppTools  @[json: serverTools]
	server_resources ?UiAppTools  @[json: serverResources]
	logging          ?EmptyObject
	sandbox          ?UiSandbox
}

// UiInitializeParams is the payload of a view's `ui/initialize` request.
pub struct UiInitializeParams {
pub:
	protocol_version string            @[json: protocolVersion]
	app_capabilities UiAppCapabilities @[json: appCapabilities]
	app_info         Implementation    @[json: appInfo]
}

// UiInitializeResult is a host's answer to `ui/initialize`.
pub struct UiInitializeResult {
pub:
	protocol_version  string             @[json: protocolVersion]
	host_capabilities UiHostCapabilities @[json: hostCapabilities]
	host_info         Implementation     @[json: hostInfo]
	host_context      UiHostContext      @[json: hostContext]
}

// UiMessageParams is the payload of `ui/message`: a content block the host
// appends to the conversation under `role`. `content` is raw JSON of a
// ContentBlock.
pub struct UiMessageParams {
pub:
	role    string
	content string @[raw]
}

// UiOpenLinkParams is the payload of `ui/open-link`.
pub struct UiOpenLinkParams {
pub:
	url string
}

// UiRequestDisplayModeParams is the payload of `ui/request-display-mode`.
pub struct UiRequestDisplayModeParams {
pub:
	mode string
}

// UiRequestDisplayModeResult is the mode actually set, which may differ from
// the requested one.
pub struct UiRequestDisplayModeResult {
pub:
	mode string
}

// UiUpdateModelContextParams is the payload of `ui/update-model-context`.
// `content` is raw JSON of a ContentBlock array and `structured_content` raw
// JSON of an object.
pub struct UiUpdateModelContextParams {
pub:
	content            string @[raw; omitempty]
	structured_content string @[json: structuredContent; raw; omitempty]
}

// UiToolInputParams is the payload of `ui/notifications/tool-input` and
// `ui/notifications/tool-input-partial`; `arguments` is raw JSON of the tool
// arguments object.
pub struct UiToolInputParams {
pub:
	arguments string @[raw]
}

// UiToolResultParams is the payload of `ui/notifications/tool-result`: a
// CallToolResult. `content` and `structured_content` are raw JSON.
pub struct UiToolResultParams {
pub:
	content            string @[raw; omitempty]
	structured_content string @[json: structuredContent; raw; omitempty]
	is_error           bool   @[json: isError]
	meta               string @[json: '_meta'; raw; omitempty]
}

// UiToolCancelledParams is the payload of `ui/notifications/tool-cancelled`.
pub struct UiToolCancelledParams {
pub:
	reason string
}

// UiResourceTeardownParams is the payload of `ui/resource-teardown`, sent by
// a host before it disposes a view.
pub struct UiResourceTeardownParams {
pub:
	reason string
}

// UiSizeChangedParams is the payload of `ui/notifications/size-changed`.
pub struct UiSizeChangedParams {
pub:
	width  f64
	height f64
}

// UiSandboxResourceReadyParams is the payload of
// `ui/notifications/sandbox-resource-ready`, which a host sends to its
// sandbox proxy with the view's HTML.
pub struct UiSandboxResourceReadyParams {
pub:
	html        string
	sandbox     string @[omitempty]
	csp         ?UiCsp
	permissions ?UiPermissions
}

// UiClientCapabilities is the MCP Apps settings object a host sends in its
// initialize capabilities: the content types it can render.
pub struct UiClientCapabilities {
pub:
	mime_types []string @[json: mimeTypes]
}

// ui_capability returns the MCP Apps settings a host declared in its
// initialize capabilities, or none when it did not declare the extension.
// This is the spec's `getUiCapability` helper: check it before registering
// UI-enabled tools.
pub fn (ctx &Context) ui_capability() ?UiClientCapabilities {
	trimmed := ctx.client_capabilities.trim_space()
	if trimmed == '' {
		return none
	}
	envelope := json.decode_standard[ExtensionCapabilities](trimmed) or { return none }
	settings := envelope.extensions[ui_extension] or { return none }
	return json.decode_standard[UiClientCapabilities](json.encode(settings)) or { return none }
}

// ui_tool_meta_json renders the `_meta` object of a tool that carries
// `_meta.ui` tool metadata.
pub fn ui_tool_meta_json(meta UiToolMeta) string {
	return '{"ui":${json.encode(meta)}}'
}

// ui_resource_meta_json renders the `_meta` object of a UI resource that
// carries `_meta.ui` resource metadata.
pub fn ui_resource_meta_json(meta UiResourceMeta) string {
	return '{"ui":${json.encode(meta)}}'
}

// with_meta_member appends a `"key":value` member to a JSON object text.
// An empty or malformed existing object is replaced by the new member alone.
fn with_meta_member(existing string, member string) string {
	trimmed := existing.trim_space()
	if trimmed.len < 2 || trimmed[0] != `{` || trimmed[trimmed.len - 1] != `}` {
		return '{${member}}'
	}
	inner := trimmed[1..trimmed.len - 1].trim_space()
	if inner == '' {
		return '{${member}}'
	}
	return '{${inner},${member}}'
}

// attach_ui_meta sets the `ui` member of the tool's `_meta` object, keeping
// the members it already carries.
pub fn (mut tool Tool) attach_ui_meta(meta UiToolMeta) {
	tool.meta = with_meta_member(tool.meta, '"ui":${json.encode(meta)}')
}

// attach_ui_meta sets the `ui` member of the resource's `_meta` object,
// keeping the members it already carries.
pub fn (mut resource Resource) attach_ui_meta(meta UiResourceMeta) {
	resource.meta = with_meta_member(resource.meta, '"ui":${json.encode(meta)}')
}

// ui_html_result wraps `html` as the `resources/read` result of the UI
// resource `uri`, carrying `meta` so the host can enforce the CSP and
// permissions of the view.
pub fn ui_html_result(uri string, html string, meta UiResourceMeta) ReadResourceResult {
	encoded_meta := json.encode(meta)
	return ReadResourceResult{
		contents: [
			ResourceContents{
				uri:       uri
				mime_type: ui_resource_mime_type
				text:      html
				meta:      if encoded_meta == '{}' { '' } else { '{"ui":${encoded_meta}}' }
			},
		]
	}
}

// add_ui_resource registers an MCP Apps view. `resource.uri` must use the
// `ui://` scheme and its content is served by `handler` as HTML; `meta`
// becomes the resource's `_meta.ui` (CSP, permissions, domain, border
// preference). The tool that renders the view links to it with
// `Tool.attach_ui_meta`.
pub fn (mut s Server) add_ui_resource(resource Resource, meta UiResourceMeta, handler ResourceHandler) ! {
	if !resource.uri.starts_with('ui://') {
		return error('mcp.Server.add_ui_resource: `${resource.uri}` must use the ui:// scheme')
	}
	if isnil(handler) {
		return error('mcp.Server.add_ui_resource: nil handler')
	}
	view := Resource{
		uri:         resource.uri
		name:        resource.name
		title:       resource.title
		description: resource.description
		mime_type:   ui_resource_mime_type
		size:        resource.size
		icons:       resource.icons
		annotations: resource.annotations
		meta:        with_meta_member(resource.meta, '"ui":${json.encode(meta)}')
	}
	s.add_resource(view, handler)!
}
