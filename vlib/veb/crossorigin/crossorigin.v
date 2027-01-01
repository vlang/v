// Package crossorigin implements tokenless Cross-Site Request Forgery (CSRF)
// protection using Fetch Metadata headers, mirroring Go 1.25's
// net/http.CrossOriginProtection.
module crossorigin

import net.http
import net.urllib
import veb

// err_cross_origin_request is returned by check for a cross-site request that
// is not exempted by a trusted origin or a bypass pattern.
pub const err_cross_origin_request = 'cross-origin request detected from Sec-Fetch-Site header'

// err_missing_fetch_site is returned by check when Sec-Fetch-Site is absent on
// an unsafe method and allow_missing_fetch_site is false.
pub const err_missing_fetch_site = 'missing Sec-Fetch-Site header on unsafe method'

// deny_message is the body written for a rejected request.
pub const deny_message = 'Forbidden: Cross-origin request rejected'

enum PatternKind {
	any
	exact_origin
	suffix_origin
	exact_path
	prefix_path
	suffix_path
}

struct BypassPattern {
mut:
	method string // uppercase HTTP method, or '' for any method
	kind   PatternKind
	value  string // exact origin, suffix host, or path fragment
	scheme string // required scheme for suffix_origin, or '' for any scheme
}

// CrossOriginProtection rejects non-safe cross-origin browser requests without
// CSRF tokens. The zero value is valid: it allows safe methods and requests with
// `Sec-Fetch-Site: same-origin`, `same-site`, or `none`, and denies everything
// else unless a trusted origin or bypass pattern applies.
pub struct CrossOriginProtection {
pub mut:
	// safe_methods are always allowed regardless of Fetch Metadata headers.
	// Applications must not mutate state on requests with safe methods.
	safe_methods []http.Method = [.get, .head, .options]
	// allow_missing_fetch_site opts into accepting unsafe requests that omit
	// Sec-Fetch-Site, for legacy clients without Fetch Metadata support.
	// Default is false: a missing header on an unsafe method is denied.
	allow_missing_fetch_site bool
mut:
	trusted_origins map[string]bool
	bypass_patterns []BypassPattern
}

// new_cross_origin_protection returns a CrossOriginProtection with the default
// safe methods (GET, HEAD, OPTIONS) and no trusted origins or bypass patterns.
pub fn new_cross_origin_protection() CrossOriginProtection {
	return CrossOriginProtection{
		safe_methods: [.get, .head, .options]
	}
}

// add_trusted_origin allows requests whose Origin header exactly matches
// `origin`, which must have the form "scheme://host[:port]" with no path,
// query, or fragment.
pub fn (mut p CrossOriginProtection) add_trusted_origin(origin string) ! {
	u := urllib.parse(origin) or {
		return error('invalid origin "${origin}": ${err.msg()}')
	}
	if u.scheme == '' {
		return error('invalid origin "${origin}": scheme is required')
	}
	if u.host == '' {
		return error('invalid origin "${origin}": host is required')
	}
	if u.path != '' || u.raw_query != '' || u.fragment != '' || u.opaque != '' {
		return error('invalid origin "${origin}": path, query, and fragment are not allowed')
	}
	if p.trusted_origins.len == 0 {
		p.trusted_origins = map[string]bool{}
	}
	p.trusted_origins[origin] = true
}

// add_bypass_pattern registers a bypass for cross-origin checks. Patterns
// match either the request's Origin header or its URL path:
//   - `*` bypasses every request (insecure).
//   - `https://example.com` matches the exact Origin header.
//   - `https://*.example.com` or `*.example.com` matches that host or any
//     subdomain in the Origin header; the scheme form also requires the scheme.
//   - `/api/*` or `/api/` matches any path with that prefix.
//   - `*/callback` matches any path with that suffix.
//   - `/api/webhook` matches that exact path.
//
// A leading uppercase HTTP method, as in `POST /api/*`, restricts a path or
// wildcard pattern to that method.
pub fn (mut p CrossOriginProtection) add_bypass_pattern(pattern string) ! {
	if pattern == '' {
		return error('invalid bypass pattern: empty pattern')
	}
	mut method := ''
	mut body := pattern
	space := pattern.index_u8(` `)
	if space >= 0 {
		prefix := pattern[..space]
		if is_method_token(prefix) {
			method = prefix
			body = pattern[space + 1..]
		}
	}
	if body == '' {
		return error('invalid bypass pattern "${pattern}": missing pattern')
	}
	mut pat := BypassPattern{ method: method }
	if body == '*' {
		pat.kind = .any
	} else if body.contains('://') {
		u := urllib.parse(body) or {
			return error('invalid origin pattern "${pattern}": ${err.msg()}')
		}
		if u.scheme == '' || u.host == '' || u.path != '' || u.raw_query != ''
			|| u.fragment != '' || u.opaque != '' {
			return error('invalid origin pattern "${pattern}": expected scheme://host[:port]')
		}
		if !u.host.contains('*') {
			pat.kind = .exact_origin
			pat.value = body
		} else {
			if !u.host.starts_with('*.') || u.host[2..] == '' || u.host[2..].contains('*') {
				return error('invalid origin pattern "${pattern}": expected scheme://*.host')
			}
			pat.kind = .suffix_origin
			pat.scheme = u.scheme
			pat.value = u.host[2..]
		}
	} else if body.starts_with('*.') {
		host := body[2..]
		if host == '' || host.contains('*') || host.contains('/') {
			return error('invalid origin pattern "${pattern}": expected *.host')
		}
		pat.kind = .suffix_origin
		pat.value = host
	} else if body.starts_with('/') || body.starts_with('*/') {
		stars := body.count('*')
		if stars > 1 || (stars == 1 && !(body.starts_with('*/') || body.ends_with('/*'))) {
			return error('invalid path pattern "${pattern}": wildcard must be at start or end')
		}
		if body.starts_with('*/') {
			if body.len == 2 {
				return error('invalid path pattern "${pattern}": empty suffix')
			}
			pat.kind = .suffix_path
			pat.value = body[2..]
		} else if body.ends_with('/*') {
			pat.kind = .prefix_path
			pat.value = body[..body.len - 1]
		} else if body.ends_with('/') {
			pat.kind = .prefix_path
			pat.value = body
		} else {
			pat.kind = .exact_path
			pat.value = body
		}
	} else {
		return error('invalid bypass pattern "${pattern}": expected origin or path pattern')
	}
	p.bypass_patterns << pat
}

// check returns an error when `req` must be rejected by cross-origin
// protection. Safe methods are always allowed. Allowed Sec-Fetch-Site values
// are `same-origin`, `same-site`, and `none`; `cross-site` and unrecognized
// values are rejected unless a trusted origin or bypass pattern matches. When
// Sec-Fetch-Site is absent on an unsafe method, the request is denied unless
// allow_missing_fetch_site is true or a bypass matches.
pub fn (p &CrossOriginProtection) check(req &http.Request) ! {
	if is_safe_method(p, req.method) {
		return
	}
	site := req.header.get(.sec_fetch_site) or { '' }
	match site {
		'same-origin', 'same-site', 'none' {
			return
		}
		'' {
			if p.allow_missing_fetch_site {
				return
			}
		}
	}
	if p.is_exempt(req) {
		return
	}
	if site == '' {
		return error(err_missing_fetch_site)
	}
	return error(err_cross_origin_request)
}

// is_allowed reports whether `req` passes cross-origin protection.
pub fn (p &CrossOriginProtection) is_allowed(req &http.Request) bool {
	p.check(req) or {
		return false
	}
	return true
}

// protect applies the cross-origin check to `ctx`, writing a 403 Forbidden
// response when the request is rejected. It returns true when allowed.
pub fn (p &CrossOriginProtection) protect(mut ctx veb.Context) bool {
	p.check(&ctx.req) or {
		deny(mut ctx)
		return false
	}
	return true
}

// middleware returns a veb middleware option that applies cross-origin
// protection before the route handler. Rejected requests receive 403 Forbidden.
pub fn (p &CrossOriginProtection) middleware[T]() veb.MiddlewareOptions[T] {
	return veb.MiddlewareOptions[T]{
		after:   false
		handler: fn [p] [T](mut ctx T) bool {
			p.check(&ctx.req) or {
				ctx.res.set_status(.forbidden)
				_ = ctx.text(deny_message)
				return false
			}
			return true
		}
	}
}

fn deny(mut ctx veb.Context) {
	ctx.res.set_status(.forbidden)
	_ = ctx.text(deny_message)
}

// is_exempt reports whether a trusted origin or a bypass pattern permits `req`.
fn (p &CrossOriginProtection) is_exempt(req &http.Request) bool {
	origin := req.header.get(.origin) or { '' }
	if origin != '' && p.trusted_origins.len > 0 && p.trusted_origins[origin] {
		return true
	}
	path := request_path(req)
	for pat in p.bypass_patterns {
		if pat.method != '' && pat.method != req.method.str() {
			continue
		}
		match pat.kind {
			.any {
				return true
			}
			.exact_origin {
				if origin == pat.value {
					return true
				}
			}
			.suffix_origin {
				if origin != '' {
					if u := urllib.parse(origin) {
						if pat.scheme == '' || u.scheme == pat.scheme {
							host := u.hostname()
							if host == pat.value || host.ends_with('.${pat.value}') {
								return true
							}
						}
					}
				}
			}
			.exact_path {
				if path == pat.value {
					return true
				}
			}
			.prefix_path {
				if path.starts_with(pat.value) {
					return true
				}
			}
			.suffix_path {
				if path.ends_with(pat.value) {
					return true
				}
			}
		}
	}
	return false
}

// request_path extracts the path from an origin-form or absolute request URL.
fn request_path(req &http.Request) string {
	if req.url == '' {
		return '/'
	}
	u := urllib.parse(req.url) or {
		return req.url.all_before('?').all_before('#')
	}
	if u.path == '' {
		return '/'
	}
	return u.path
}

// is_safe_method reports whether method is allowlisted, falling back to the
// default safe methods when a zero-value CrossOriginProtection is used.
fn is_safe_method(p &CrossOriginProtection, method http.Method) bool {
	if p.safe_methods.len > 0 {
		return method in p.safe_methods
	}
	return method == .get || method == .head || method == .options
}

// is_method_token reports whether s is an uppercase HTTP method token.
fn is_method_token(s string) bool {
	if s.len == 0 {
		return false
	}
	for b in s.bytes() {
		if b < `A` || b > `Z` {
			return false
		}
	}
	return true
}
