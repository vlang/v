import json2
import x.secret

struct Config {
	token secret.Secret
	label string
}

fn test_secret_str_and_interpolation_redact() {
	plaintext := 'sk-super-secret-12345'
	s := secret.new(plaintext)

	assert s.str() == secret.redacted_marker
	assert '${s}' == '[REDACTED]'
	assert 'config=${s}'.contains(plaintext) == false
}

fn test_secret_json_encoding_redacts() {
	plaintext := 'sk-super-secret-12345'
	s := secret.new(plaintext)

	encoded := json2.encode(s)
	assert encoded == '"[REDACTED]"'
	assert encoded.contains(plaintext) == false

	nested := json2.encode(Config{
		token: s
		label: 'demo'
	})
	assert nested.contains('"[REDACTED]"')
	assert nested.contains(plaintext) == false
}

fn test_secret_reveal_roundtrip() {
	plaintext := 'sk-super-secret-12345'
	s := secret.new(plaintext)

	assert secret.reveal(s) == plaintext
	// Revealing does not change redaction behavior.
	assert '${s}' == secret.redacted_marker
	assert json2.encode(s) == '"[REDACTED]"'
}
