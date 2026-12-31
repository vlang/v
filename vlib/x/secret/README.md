# secret

A formatting and serialization guard for sensitive strings in V.

Inspired by Kujo's secure AI scripting primitives: secrets handled by an AI
runtime should not accidentally leak into logs, traces, or JSON payloads.

## API

- `secret.new(value)` / `secret.Secret`: wrap a sensitive string.
- `secret.reveal(s)`: the single explicit unwrapping API, returning the plaintext.
- `s.str()` and `s.to_json()`: return `[REDACTED]` (`secret.redacted_marker`).

`println(s)`, `${s}`, and `json2.encode(...)` all produce `[REDACTED]`, including
when a `Secret` is a field of another struct.

```v
import json2
import x.secret

fn main() {
	s := secret.new('api-key-123')
	println(s)
	println('token=${s}')
	println(json2.encode(s))
	token := secret.reveal(s)
	assert token == 'api-key-123'
}
```

This prints `[REDACTED]`, `token=[REDACTED]`, and `"[REDACTED]"`; `reveal()`
returns the plaintext only to the caller.

## Limitations

This is **not** memory zeroization. The wrapped string is an ordinary V string,
and V's garbage collector may retain its plaintext in heap memory. It does not
protect against core dumps, process memory inspection, or code that explicitly
calls `reveal()` and then prints the result. Use OS-level protection (e.g.
locked memory or a secrets manager) when that threat model matters.

## Tests

```sh
./vnew -silent test vlib/x/secret/
```
