module vfs

import crypto.sha256
import strings

// Name markers are reserved. A literal `~` in a URI is percent-encoded, so a
// component starting with `~` can only come from the driver, never from a
// remote name.
const empty_component = '~empty'
const opaque_component = '~opaque'
const raw_component = '~raw'
const scheme_component = '~scheme'
const suffix_component = '~suffix'
const value_component = '~value'
const server_component = '~server-'
const sha256_component = '~sha256-'
const uri_component = '~uri-'

// A Linux name is limited to 255 bytes and a path to 4096. mcpfs keeps its
// generated paths well below the path limit so suffixes and hashes still fit.
const max_component_bytes = 255
const max_path_bytes = 3000

// encode_component maps one remote name to one filesystem component. The empty
// name becomes `~empty`; unsafe bytes, a literal percent or tilde, and the dot
// segments `.` and `..` become uppercase percent-encoding. A component longer
// than the name limit becomes `~sha256-` plus the hex SHA-256 of its encoding.
pub fn encode_component(value string) string {
	if value.len == 0 {
		return empty_component
	}
	allow_dot := value != '.' && value != '..'
	return bounded_component(encode_bytes(value, allow_dot))
}

// bounded_component caps a component at the Linux name limit. An overlong name
// keeps no prefix: it becomes `~sha256-` plus the hex SHA-256 of the full value,
// so two names that share a long prefix stay distinct.
pub fn bounded_component(value string) string {
	if value.len <= max_component_bytes {
		return value
	}
	return sha256_component + sha256.hexhash(value)
}

fn encode_bytes(value string, allow_dot bool) string {
	mut out := strings.new_builder(value.len + 8)
	for b in value.bytes() {
		if is_name_byte(b) || (allow_dot && b == `.`) {
			out.write_u8(b)
		} else {
			out.write_string('%${b:02X}')
		}
	}
	return out.str()
}

fn is_name_byte(b u8) bool {
	return (b >= `a` && b <= `z`) || (b >= `A` && b <= `Z`) || (b >= `0` && b <= `9`)
		|| b == `_` || b == `-`
}

// uri_path maps a URI to path components without normalizing it. The scheme is
// preserved, a hierarchical URI keeps its authority and slash-separated path,
// and a non-hierarchical URI gets `~opaque` after the scheme. Empty segments
// become `~empty`. A query string or fragment stays on the final component
// after `~suffix`. A URI whose path would exceed the path limit collapses to
// its scheme plus `~uri-` and the hex SHA-256 of the whole URI.
pub fn uri_path(uri string) []string {
	colon := uri.index(':') or { return [raw_component, encode_component(uri)] }
	scheme := uri[..colon]
	mut rest := uri[colon + 1..]
	mut path := [encode_component(scheme)]
	if rest.starts_with('//') {
		rest = rest[2..]
	} else {
		path << opaque_component
	}
	mut suffix := ''
	mut base := rest
	for i, b in rest.bytes() {
		if b == `?` || b == `#` {
			base = rest[..i]
			suffix = rest[i..]
			break
		}
	}
	mut length := path[0].len + 1
	segments := base.split('/')
	for i, segment in segments {
		mut part := encode_component(segment)
		if i == segments.len - 1 && suffix.len > 0 {
			part = bounded_component(part + suffix_component + encode_component(suffix))
		}
		length += part.len + 1
		if length > max_path_bytes {
			return [path[0], uri_component + sha256.hexhash(uri)]
		}
		path << part
	}
	return path
}

// resource_path maps a resource URI under the `resources/` namespace.
pub fn resource_path(uri string) []string {
	mut path := ['resources']
	path << uri_path(uri)
	return path
}

// skill_path maps a URI into the `skills/` namespace. A `skill://` URI drops
// its scheme because the namespace already says it; any other scheme is kept
// below `~scheme` so it cannot collide with `skill://` names.
pub fn skill_path(uri string) []string {
	parts := uri_path(uri)
	mut path := ['skills']
	if uri.starts_with('skill://') {
		path << parts[1..]
	} else {
		path << scheme_component
		path << parts
	}
	return path
}

// tool_path maps a tool name under the `tools/` namespace.
pub fn tool_path(name string) []string {
	return ['tools', encode_component(name)]
}

// collision_name prefixes a merged entry with its server name when two servers
// advertise the same path. The result is bounded like any other component.
pub fn collision_name(server string, name string) string {
	return bounded_component('${encode_component(server)}:${name}')
}

// server_dir_name is the top-level directory of one server in a multi-server
// mount. Names that would collide with the generated namespaces or with
// `search` get the reserved `~server-` prefix.
pub fn server_dir_name(server string) string {
	if server in ['search', 'tools', 'resources', 'skills'] {
		return server_component + server
	}
	return encode_component(server)
}
