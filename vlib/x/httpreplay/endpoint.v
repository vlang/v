module httpreplay

import net.urllib

// endpoint_matches reports whether a parsed request URL falls under an allowlist
// prefix of the form `scheme://host[:port][/path-prefix]`.
// Query strings and fragments are ignored for allowlist matching.
// Dot segments, backslashes, and percent-encoded separators or dot segments
// are rejected so that a client's own path normalization cannot escape prefix.
fn endpoint_matches(prefix string, target urllib.URL) bool {
	allowed := urllib.parse(prefix) or { return false }
	if !safe_endpoint_path(allowed.raw_path, allowed.path)
		|| !safe_endpoint_path(target.raw_path, target.path) {
		return false
	}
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
	allowed_path := normalize_endpoint_path(allowed.path)
	if allowed_path == '' {
		return true
	}
	// urllib has already decoded percent escapes. Reject ambiguous paths
	// before comparing a restricted prefix with the request.
	req_path_raw := target.path
	for segment in req_path_raw.split('/') {
		if segment == '.' || segment == '..' {
			return false
		}
	}
	req_path := normalize_endpoint_path(req_path_raw)
	if req_path == allowed_path {
		return true
	}
	if !req_path.starts_with(allowed_path) {
		return false
	}
	return req_path[allowed_path.len] == `/`
}

// safe_endpoint_path rejects raw and decoded paths carrying dot segments,
// backslashes, NUL bytes, or encoded separators that clients may normalize
// differently from the literal path.
fn safe_endpoint_path(raw string, decoded string) bool {
	for candidate in [raw, decoded] {
		if candidate.contains('\\') || candidate.contains('\x00') {
			return false
		}
		for part in candidate.split('/') {
			unesc := urllib.path_unescape(part) or { return false }
			if unesc == '.' || unesc == '..' || unesc.contains('/')
				|| unesc.contains('\\') || unesc.contains('\x00') {
				return false
			}
		}
	}
	return true
}

// normalize_endpoint_path gives a path a leading slash and drops trailing
// slashes, but never collapses dot segments (rejected by safe_endpoint_path).
fn normalize_endpoint_path(path string) string {
	p := if path.starts_with('/') { path } else { '/' + path }
	return p.trim_right('/')
}
