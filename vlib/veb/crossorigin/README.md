# Cross-origin protection (tokenless CSRF)

`veb.crossorigin` ports Go 1.25's [net/http.CrossOriginProtection][go-doc]
to V. It rejects unsafe cross-site browser requests using Fetch Metadata
(`Sec-Fetch-Site`), without issuing or verifying CSRF tokens.

## Reference

- Go documentation: <https://pkg.go.dev/net/http#CrossOriginProtection>
- Go 1.25 source: <https://cs.opensource.google/go/go/+/refs/tags/go1.25.0:src/net/http/csrf.go>
- MDN: <https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Sec-Fetch-Site>

## Decision rules

`check(req)` allows a request when any of the following hold:

1. `req.method` is in `safe_methods` (default: `GET`, `HEAD`, `OPTIONS`).
2. `Sec-Fetch-Site` is `same-origin`, `same-site`, or `none`.
3. A trusted `Origin` exactly matches an origin added with `add_trusted_origin`.
4. A pattern added with `add_bypass_pattern` matches the request.
5. `Sec-Fetch-Site` is absent **and** `allow_missing_fetch_site` is `true`.

Otherwise `check` returns an error: `err_cross_origin_request` for a present but
untrusted `Sec-Fetch-Site`, or `err_missing_fetch_site` when the header is
absent on an unsafe method. `is_allowed` wraps `check` as a boolean.

Applications must never mutate state in response to `GET`, `HEAD`, or `OPTIONS`.

## Usage

```v ignore
import veb
import veb.crossorigin

pub struct App {
	veb.Middleware[veb.Context]
}

fn main() {
	mut p := crossorigin.new_cross_origin_protection()
	p.add_trusted_origin('https://app.example.com') or { panic(err) }
	p.add_bypass_pattern('POST /api/webhooks/*') or { panic(err) }

	mut app := &App{}
	app.use(p.middleware[veb.Context]())
	veb.run[App, veb.Context](mut app, 8080)
}
```

For a plain `veb.Context`, call `p.protect(mut ctx)`: it returns `true` when the
request is allowed and writes a `403 Forbidden` response otherwise.

To accept legacy clients that do not send Fetch Metadata headers, explicitly
opt in with `p.allow_missing_fetch_site = true`. Note that this weakens CSRF
protection for such clients.

## Bypass pattern syntax

`add_bypass_pattern` accepts:

| Pattern | Meaning |
| --- | --- |
| `*` | Bypass every request (insecure) |
| `https://example.com` | Exact `Origin` header match |
| `https://*.example.com` | Matching scheme and host or subdomain in `Origin` |
| `*.example.com` | Matching host or subdomain in `Origin`, any scheme |
| `/api/*`, `/api/` | Request path prefix |
| `*/callback` | Request path suffix |
| `/api/webhook` | Exact request path |

Prefix an uppercase HTTP method to restrict a pattern, for example
`POST /api/webhooks/*`. Path matching ignores the URL query and fragment.

Trusted origins must have the form `scheme://host[:port]` with no path, query,
or fragment; `add_trusted_origin` and `add_bypass_pattern` return an error on
malformed input.

## Comparison with `veb.csrf`

| Aspect | `veb.crossorigin` | `veb.csrf` |
| --- | --- | --- |
| Mechanism | Fetch Metadata + `Origin` | Double-submit cookie + HMAC token |
| State / cookies | None | Requires a secret and CSRF cookies |
| Form changes | None | Hidden token input in every form |
| Browser support | Modern browsers (Fetch Metadata since 2023) | Any browser with cookies |
| Legacy header fallback | Opt-in flag | Origin/Referer checks |
| Deny status | `403 Forbidden` | `401 Unauthorized` |
| Uses `veb.MiddlewareOptions` | Yes | Yes |

`veb.csrf` is appropriate when you need protection for clients without Fetch
Metadata headers or want token-bound sessions. `veb.crossorigin` is a lighter
default for modern browser applications.

## Differences from Go 1.25

- Go allows `Sec-Fetch-Site: same-site`; this port also allows it, as requested
  by Fetch Metadata semantics. Note that Go 1.25 rejects `same-site` unless
  exempted, because a sibling subdomain can be attacker-controlled.
- Go fails open when `Sec-Fetch-Site` is absent and `Origin` is absent or its
  host matches `Host`. This port defaults to deny on unsafe requests without
  `Sec-Fetch-Site`; set `allow_missing_fetch_site = true` to opt into Go-like
  legacy behavior.
- `add_bypass_pattern` uses the origin/path wildcard syntax documented above
  rather than Go's `ServeMux` patterns (used by
  `CrossOriginProtection.AddInsecureBypassPattern`), and returns an error on
  invalid input.

[go-doc]: https://pkg.go.dev/net/http#CrossOriginProtection
