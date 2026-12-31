// Module secret provides a small wrapper that redacts sensitive values in
// formatting and serialization.
//
// This is a formatting/serialization guard, not memory zeroization. V's garbage
// collector may retain the plaintext string in memory, so this type does not
// protect against memory dumps or process inspection.
module secret

// redacted_marker is emitted by `str()` and `to_json()` instead of the wrapped value.
pub const redacted_marker = '[REDACTED]'

// Secret wraps a sensitive string so that formatting and JSON encoding produce
// a redacted marker instead of the plaintext value.
pub struct Secret {
	value string
}

// new wraps `value` in a Secret.
pub fn new(value string) Secret {
	return Secret{ value: value }
}

// reveal returns the wrapped plaintext string. Only call this at the point where
// the secret is required, and avoid logging or serializing the result.
pub fn reveal(s Secret) string {
	return s.value
}

// str returns the redacted marker so that `println(s)` and `${s}` never expose
// the wrapped value.
pub fn (s Secret) str() string {
	return redacted_marker
}

// to_json implements json2.JsonEncoder so that `json2.encode(s)` and structs
// containing Secret fields serialize the redacted marker instead of plaintext.
pub fn (s Secret) to_json() string {
	return '"${redacted_marker}"'
}
