## Description

`x.webauthn` verifies WebAuthn (Level 2/3) registration and authentication
ceremonies on the server side. It parses `clientDataJSON`, the attestation
object and the authenticator data, checks the relying party id hash and the
user presence/verification flags, and verifies the credential signature. It
does not store credentials or manage sessions: the caller keeps the returned
credential id, public key and sign count and decides what a sign count
regression means.

Supported signature algorithms:

- `ES256` (ECDSA P-256 with SHA-256), through `crypto.ecdsa`.
- `EdDSA` (Ed25519), through `crypto.ed25519`.

`RS256`/`PS256` and the other RSA algorithms are rejected with an explicit
"unsupported algorithm" error because vlib has no RSA implementation yet.

Supported attestation statement formats:

- `none`.
- `packed` in its self attestation form (`{alg, sig}`). Statements carrying an
  `x5c` certificate chain are rejected, since certificate chain validation is
  out of scope.

## Example

```v
import x.webauthn

fn verify_registration_response(client_data_json []u8,
	attestation_object []u8) !webauthn.RegistrationResult {
	return webauthn.verify_registration(
		rp_id:              'example.com'
		origins:            ['https://example.com']
		challenge:          'the-challenge-you-sent'
		client_data_json:   client_data_json
		attestation_object: attestation_object
	)
}

fn verify_assertion_response(client_data_json []u8, authenticator_data []u8,
	signature []u8, credential webauthn.RegistrationResult) !webauthn.AssertionResult {
	result := webauthn.verify_assertion(
		rp_id:              'example.com'
		origins:            ['https://example.com']
		challenge:          'the-challenge-you-sent'
		client_data_json:   client_data_json
		authenticator_data: authenticator_data
		signature:          signature
		public_key:         credential.public_key
		stored_sign_count:  credential.sign_count
	)!
	if result.possible_clone {
		eprintln('warning: the signature counter did not increase')
	}
	return result
}

fn main() {
	challenge := webauthn.new_challenge() or { panic(err) }
	println(challenge)
}
```
