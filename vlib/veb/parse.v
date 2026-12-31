module veb

import net.urllib
import net.http
import json2

// Parsing function attributes for methods and path.
fn parse_attrs(name string, attrs []string) !([]http.Method, string, string) {
	if attrs.len == 0 {
		return [http.Method.get], '/${name}', ''
	}

	mut x := attrs.clone()
	mut methods := []http.Method{}
	mut path := ''
	mut host := ''
	mut handler_metadata := false
	mut handler_metadata_name := ''

	for i := 0; i < x.len; {
		attr := x[i]
		attru := attr.to_upper()
		m := http.method_from_str(attru)
		if attru == 'UNSAFE' {
			x.delete(i)
			continue
		}
		if attr.starts_with('description:') {
			x.delete(i)
			continue
		}
		if attru == 'GET' || m != .get {
			methods << m
			x.delete(i)
			continue
		}
		if attr.starts_with('/') {
			if path != '' {
				return http.MultiplePathAttributesError{}
			}
			path = attr
			x.delete(i)
			continue
		}
		attribute_name := attr.all_before(':').all_after_last('.')
		if attribute_name == 'OpenApi' {
			if handler_metadata {
				return error('a route can declare only one handler-level OpenAPI metadata method')
			}
			handler_metadata = true
			if attr.contains(':') {
				handler_metadata_name = attr.all_after(':').trim_space().trim('\'"')
			}
			x.delete(i)
			continue
		}
		if attribute_name == 'OpenApi_handler' {
			handler_metadata_name = attr.all_after(':').trim_space().trim('\'"')
			x.delete(i)
			continue
		}
		if attribute_name in [
			'OpenApiSummary',
			'OpenApiSummary_value',
			'OpenApiOperationId',
			'OpenApiOperationId_value',
		] {
			x.delete(i)
			continue
		}
		if attribute_name == 'McpTool' || attribute_name.starts_with('McpTool_') {
			x.delete(i)
			continue
		}
		if attr.starts_with('host:') {
			host = attr.all_after('host:').trim_space().trim('\'"')
			x.delete(i)
			continue
		}
		i++
	}
	if handler_metadata && handler_metadata_name == '' {
		return error('handler-level OpenAPI metadata method name must not be empty')
	}
	if x.len > 0 {
		return http.UnexpectedExtraAttributeError{
			attributes: x
		}
	}
	if methods.len == 0 {
		methods = [http.Method.get]
	}
	if path == '' {
		path = '/${name}'
	}
	// Make host lowercase for case-insensitive comparisons
	return methods, path, host.to_lower()
}

fn parse_query_from_url(url urllib.URL) map[string]string {
	mut query := map[string]string{}
	for qvalue in url.query().data {
		query[qvalue.key] = qvalue.value
	}
	return query
}

const boundary_start = 'boundary='

struct FileData {
pub:
	filename     string
	content_type string
	data         string
}

fn request_content_encoding(request &http.Request) string {
	encoding := request.header.get(.content_encoding) or { return '' }
	if request.header.values(.content_encoding).len != 1 {
		return ''
	}
	return encoding.trim(' \t').to_lower()
}

fn multipart_boundary(ct []string) !string {
	boundaries := ct[1..].filter(it.len >= boundary_start.len
		&& it[..boundary_start.len].to_lower() == boundary_start)
	if boundaries.len == 0 {
		return error('missing form-data boundary')
	}
	if boundaries.len > 1 {
		return error('detected more than one form-data boundary')
	}
	return boundaries[0][boundary_start.len..]
}

// Leave encoded bodies to the registered decoder. JSON still requires an
// object before the handler runs, even when the route has no decoder.
fn parse_initial_form(request http.Request) !(map[string]string, map[string][]http.FileData, bool) {
	if request.method in methods_with_form
		&& request_content_encoding(request) in ['gzip', 'x-gzip', 'zstd'] {
		content_type := request.header.get(.content_type) or { '' }
		media_type := content_type.all_before(';').trim(' \t').to_lower()
		if media_type == 'multipart/form-data' {
			multipart_boundary(content_type.split(';').map(it.trim_left(' \t')))!
		}
		return map[string]string{}, map[string][]http.FileData{}, media_type == json_media_type
	}
	form, files := parse_form_from_request(request)!
	return form, files, false
}

// TODO: fix windows files? (CLRF) issues, maybe it is in the `net` module
fn parse_form_from_request(request http.Request) !(map[string]string, map[string][]http.FileData) {
	if request.method !in [http.Method.post, .put, .patch] {
		return map[string]string{}, map[string][]http.FileData{}
	}
	ct := request.header.get(.content_type) or { '' }.split(';').map(it.trim_left(' \t'))
	media_type := ct[0].trim(' \t').to_lower()
	if media_type == 'multipart/form-data' {
		boundary := multipart_boundary(ct)!
		if boundary.len > 0 && boundary[0] == `"` {
			// quotes are send by our http.post_multipart_form/2:
			return http.parse_multipart_form(request.data, boundary.trim('"'))
		}
		// Firefox and other browsers, do not use quotes around the boundary:
		return http.parse_multipart_form(request.data, boundary)
	}
	if media_type == json_media_type {
		return parse_json_form(request.data)
	}
	return http.parse_form(request.data), map[string][]http.FileData{}
}

// json_media_type is the content type a JSON request body is read as.
const json_media_type = 'application/json'

// parse_json_form decodes a JSON object body into the same flat form map a
// urlencoded body fills, so a handler reads `ctx.form['name']` whichever
// encoding the client used.
// A nested object or an array is skipped rather than flattened: a form field
// holds one scalar value, and handing a handler a mangled copy of the structure
// would hide the fact that it needs a typed decode instead. A body that is not
// a JSON object is an error, so it never looks like an empty form.
fn parse_json_form(body string) !(map[string]string, map[string][]http.FileData) {
	values := json2.decode[json2.Any](body) or {
		return error('the JSON body is not an object: ${err.msg()}')
	}
	if values !is map[string]json2.Any {
		return error('the JSON body is not an object')
	}
	mut form := map[string]string{}
	for key, value in values {
		if scalar := json_form_value(value) {
			form[key] = scalar
		}
	}
	return form, map[string][]http.FileData{}
}

// json_form_value renders one decoded JSON value as a form field value, or
// returns `none` for the shapes a flat map cannot represent.
fn json_form_value(value json2.Any) ?string {
	if value is map[string]json2.Any || value is []json2.Any || value is json2.Null {
		return none
	}
	return value.str()
}

// route_attrs_strings converts the typed comptime attribute view (`[]VAttribute`)
// into the legacy string-token form consumed by parse_attrs / has_route_attributes.
fn route_attrs_strings(attrs []VAttribute) []string {
	mut out := []string{}
	for attr in attrs {
		if attr.has_arg && attr.name == 'description' {
			// route_description removes the outer delimiters. Keep quotes and
			// whitespace that belong to the decoded description itself.
			out << "description: '${attr.arg}'"
		} else if attr.has_arg {
			out << '${attr.name}: ${attr.arg}'
		} else {
			out << attr.name
		}
	}
	return out
}

fn has_route_attributes(attrs []string) bool {
	if attrs.len == 0 {
		return false
	}
	for attr in attrs {
		attru := attr.to_upper()
		if attru in ['GET', 'POST', 'PUT', 'PATCH', 'DELETE', 'HEAD', 'OPTIONS'] {
			return true
		}
		if attr.starts_with('/') {
			return true
		}
		if attr.starts_with('host:') {
			return true
		}
	}
	return false
}
