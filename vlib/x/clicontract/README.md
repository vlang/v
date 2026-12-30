# clicontract

Versioned, redacted machine-readable CLI contracts for V tools.

The module defines a small exit-code policy by failure class and a structured
`ErrorEnvelope` for JSON diagnostic payloads. Human-readable text belongs on
stderr; structured payloads belong on stdout. Additive fields are introduced
under `contract_version` so consumers can detect format changes.

## Exit-code policy

| Code | Constant | Failure class |
| --- | --- | --- |
| 2 | `exit_usage` | Invalid flags, arguments, or usage |
| 3 | `exit_parse` | Malformed input, config, or counter data |
| 4 | `exit_runtime` | Runtime failure during execution |
| 5 | `exit_io` | Missing, unreadable, or unwritable files |
| 6 | `exit_internal` | Unexpected internal error |

Tools may keep their existing exit codes for backwards compatibility; the
constants provide a target for new `--json` diagnostic paths.

## Error envelope

`error_envelope` builds an `ErrorEnvelope` with `contract_version`, `code`,
`message`, `severity` and `subsystem`. `file`, `line`, `column` and `details`
are optional. To supply these fields, construct an `ErrorEnvelope` directly.
Its version defaults to `clicontract.version`. Use `to_json()` to render the
diagnostic, since fields supplied directly can contain unfiltered text.

`redact_secrets` masks Bearer tokens, Basic authorization headers, URL userinfo,
`sk-` and `ghp_` keys with `[REDACTED]`. It also masks values named `api_key`,
`api-key`, `apikey`, `token`, `secret` or `password` in assignments, colon-separated
pairs and JSON fields. The name can follow a prefix ending in `_` or `-`, as in
`--password`, `DB_PASSWORD` or `access_token`. Quoted values allow escaped quotes, including in
nested assignments such as `token: api_key="sample value"` or `token: "password": "sample value"`.
Quoted keys accept both `=` and `:`. Nested assignment keys stay on the same line. Arrays and
objects after either separator can contain spaces, line breaks and nested values. The filter
masks attached suffixes too, so `password=["a", "sample value"]suffix ok` becomes
`password=[REDACTED] ok`. It also masks padding such as `abc,def==`. After a comma, an
unknown fragment ending in `=` before whitespace stays masked, as in `token=abc,def= failed`.
Named secrets such as `secret= "sample value"` still start a separate assignment.

The filter handles escaped quotes in diagnostics inside JSON object values and array elements.
JSON field names may have line breaks before the colon. For a quoted secret field name, the
filter replaces the entire value with `"[REDACTED]"` and preserves adjacent fields.

The serializer filters all string fields. Keep sensitive data out of diagnostics, since
unrecognized formats can still appear in the output.

`to_json` emits one deterministic JSON object with a fixed member order and
omits optional members that are none.

```v
import x.clicontract

fn main() {
	env := clicontract.error_envelope('io', 'api_key=secretvalue', 'error', 'v cover')
	println(env.to_json())
	// {"contract_version":"v1","code":"io","message":"api_key=[REDACTED]",
	//  "severity":"error","subsystem":"v cover"}
}
```

## Current adopters

`v cover --json` writes `contract_version` alongside its existing report
members.
