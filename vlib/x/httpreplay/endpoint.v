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
	if allowed.hostname().to_lower() != target.hostname().to_lower() {
		return false
	}
	port := allowed.port()
	if port != '' && port != target.port() {
		return false
	}
	allowed_path := allowed.path.trim_right('/')
	if allowed_path == '' {
		return true
	}
	// urllib has already decoded percent escapes. Reject ambiguous paths
	// before comparing a restricted prefix with the request.
	req_path := target.path
	for segment in req_path.split('/') {
		if segment == '.' || segment == '..' {
			return false
		}
	}
	if req_path == allowed_path {
		return true
	}
	if !req_path.starts_with(allowed_path) {
		return false
	}
	return req_path[allowed_path.len] == `/`
}
