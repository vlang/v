# httpreplay

Deterministic, on-disk HTTP response cassettes for V, inspired by Kujo's secure
AI scripting primitives (`docs/SECURE_AI_SCRIPTING.md`, `docs/AI_RUNTIME.md`).

This module is stdlib-only and never performs network I/O itself. Callers own
the live HTTP request when running in `record` or `fallthrough` mode.

## Cassette keys

Each exchange is stored as `<dir>/<sha256>.json`, where the hash covers framed
fields derived from the method, URL, and canonical request body:

- method is trimmed and uppercased,
- canonical body converts CRLF to LF and trims outer whitespace,
- lengths frame each field so distinct inputs cannot collide by concatenation.

JSON object key order in request bodies is **not** normalized; canonicalize
structured bodies before calling `lookup`/`store` if key order can vary.

Request bodies are never written to disk; only their hash is persisted.

## Modes

- `.strict`: fail closed. A miss returns an error and must never fall through to
  the network.
- `.record`: a miss signals the caller to perform the live request and call
  `store()`.
- `.fallthrough`: a miss signals the caller that falling through to live HTTP is
  allowed.

All misses return an error whose message starts with `httpreplay.err_no_cassette`;
use `httpreplay.is_miss(err)` to detect them.

## Endpoint allowlist

`replay.set_allowed_endpoints(['https://api.example.com:8443/v1'])` restricts
`lookup`, `store`, and `check_endpoint` to matching URLs. A prefix has the form
`scheme://host[:port][/path-prefix]`:

- scheme and host are case-insensitive,
- an explicit port must match exactly, while a prefix without a port matches any
  port on that host,
- a path prefix matches whole path segments (`/v1` matches `/v1` and `/v1/ask`,
  not `/v10`),
- query strings and fragments are ignored.

An empty allowlist (the default) allows all endpoints. Set one explicitly for
AI-driven scripts so prompt-derived URLs cannot reach arbitrary hosts.

## Redaction and sharing

Sensitive response headers (`authorization`, `proxy-authorization`,
`x-api-key`, `cookie`, case-insensitive) are replaced with `[REDACTED]` when
cassettes are written by `store()` or `save()`. In-memory responses keep their
original headers.

Response bodies are **not** redacted and may contain prompt-derived content,
tokens, or personal data. Review cassettes before committing or sharing them.

## Example

```v
import x.httpreplay

fn main() {
	mut replay := httpreplay.new('./cassettes', .record)!
	replay.set_allowed_endpoints(['https://api.example.com/v1'])

	// On a miss in record mode, the caller fetches live and stores the response.
	replay.store('GET', 'https://api.example.com/v1/items', '', httpreplay.Response{
		status:  200
		headers: {
			'authorization': 'Bearer secret-token'
			'content-type':  'application/json'
		}
		body:    '{"items":[]}'
	})!

	strict := httpreplay.load('./cassettes')!
	resp := strict.lookup('GET', 'https://api.example.com/v1/items', '')!
	println('${resp.status} ${resp.body}')
}
```

## Tests

```sh
./vnew -silent test vlib/x/httpreplay/
```
