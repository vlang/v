module httpreplay

import net.urllib

// endpoint_matches reports whether a parsed request URL falls under an allowlist
// prefix of the form `scheme://host[:port][/path-prefix]`.
// Query strings and fragments are ignored for allowlist matching.
fn endpoint_matches(prefix string, target urllib.URL) bool {
	allowed := urllib.parse(prefix) or { return false }
	if allowed.scheme.to_lower() != target.scheme.to_lower() {
		return false
	}
	allowed_host := allowed.host.to_lower()
	target_host := target.host.to_lower()
	if allowed_host.contains(':') {
		if allowed_host != target_host {
			return false
		}
	} else if host_without_port(target_host) != allowed_host {
		return false
	}
	allowed_path := allowed.path.trim_right('/')
	if allowed_path == '' {
		return true
	}
	req_path := target.path
	if req_path == allowed_path {
		return true
	}
	if !req_path.starts_with(allowed_path) {
		return false
	}
	return req_path[allowed_path.len] == `/`
}

// host_without_port strips an optional port from a lowercased host.
// IPv6 literals in brackets are preserved.
fn host_without_port(host string) string {
	if host.starts_with('[') {
		if idx := host.index_after(']', 1) {
			return host[..idx + 1]
		}
		return host
	}
	if idx := host.last_index(':') {
		return host[..idx]
	}
	return host
}
