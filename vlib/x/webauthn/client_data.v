module webauthn

import json2

// clientDataJSON `type` values defined by the WebAuthn spec.
const client_data_type_create = 'webauthn.create'
const client_data_type_get = 'webauthn.get'

// ClientData is the subset of clientDataJSON that the verifier needs
// (WebAuthn §5.8.1). `crossOrigin` is optional because older clients omit it.
struct ClientData {
	typ          string @[json: 'type']
	challenge    string
	origin       string
	cross_origin ?bool @[json: 'crossOrigin']
}

// verify_client_data parses clientDataJSON and checks its type, challenge,
// origin and crossOrigin fields. The challenge must be non-empty and match
// exactly; origins match exactly too (no prefix or suffix matching).
fn verify_client_data(raw []u8, expected_type string, challenge string, origins []string) ! {
	if raw.len == 0 {
		return error('webauthn: clientDataJSON is empty')
	}
	if challenge == '' {
		return error('webauthn: expected challenge is empty')
	}
	if origins.len == 0 {
		return error('webauthn: no allowed origins were provided')
	}
	data := json2.decode[ClientData](raw.bytestr()) or {
		return error('webauthn: invalid clientDataJSON: ${err}')
	}
	if data.typ != expected_type {
		return error('webauthn: clientDataJSON type is "${data.typ}", expected "${expected_type}"')
	}
	if data.challenge == '' {
		return error('webauthn: clientDataJSON challenge is empty')
	}
	if data.challenge != challenge {
		return error('webauthn: challenge mismatch')
	}
	if data.origin !in origins {
		return error('webauthn: origin "${data.origin}" is not allowed')
	}
	if cross := data.cross_origin {
		if cross {
			return error('webauthn: crossOrigin must not be true')
		}
	}
}
