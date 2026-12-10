// Package webauthn implements server-side verification of WebAuthn
// (Level 2/3) registration and authentication ceremonies.
//
// The module verifies the client data, authenticator data, attestation
// statements and signatures produced by an authenticator. It does not manage
// credentials, sessions or challenges itself. A relying party typically:
//
//  1. calls `new_challenge` and sends the challenge to the client,
//  2. calls `verify_registration` with the client's response and stores the
//     returned credential id, public key and sign count,
//  3. later calls `verify_assertion` with a fresh challenge and the stored
//     credential, then decides what to do with the reported sign count.
//
// Supported signature algorithms are ES256 (ECDSA P-256 with SHA-256) and
// EdDSA (Ed25519). RS256/PS256 and the other RSA algorithms are rejected with
// an explicit error because vlib has no RSA implementation.
module webauthn

import crypto.rand
import crypto.sha256
import encoding.base64
import encoding.cose

const challenge_len = 32

// new_challenge returns a fresh ceremony challenge: 32 cryptographically
// random bytes from `crypto.rand`, encoded as unpadded base64url
// (RFC 4648 §5), ready to be placed in clientDataJSON.
pub fn new_challenge() !string {
	bytes := rand.bytes(challenge_len)!
	return base64.url_encode(bytes)
}

// RegistrationOptions is the input of `verify_registration`.
@[params]
pub struct RegistrationOptions {
pub:
	// rp_id is the relying party identifier, e.g. "example.com". Its SHA-256
	// must equal the rpIdHash in the authenticator data.
	rp_id string
	// origins lists every accepted clientDataJSON origin, e.g.
	// ["https://example.com"]. Matching is exact, never a prefix match.
	origins []string
	// challenge is the unpadded base64url challenge that was sent to the
	// client. It must be non-empty and equal the clientDataJSON challenge.
	challenge string
	// client_data_json is the raw clientDataJSON bytes returned by the client.
	client_data_json []u8
	// attestation_object is the raw CBOR attestationObject returned by the
	// client.
	attestation_object []u8
	// require_user_verification rejects the ceremony when the UV flag is unset.
	require_user_verification bool
}

// RegistrationResult is the verified output of `verify_registration`. Store
// `credential_id`, `public_key` and `sign_count` for later assertions.
pub struct RegistrationResult {
pub:
	// credential_id is the raw credential id created by the authenticator.
	credential_id []u8
	// public_key is the parsed COSE credential public key.
	public_key cose.Key
	// algorithm is the COSE signature algorithm of `public_key`.
	algorithm cose.Algorithm
	// aaguid identifies the authenticator model (16 bytes, often all zero).
	aaguid []u8
	// sign_count is the authenticator's signature counter at creation time.
	sign_count u32
	// attestation_format is the verified attestation statement format, e.g.
	// "none" or "packed".
	attestation_format string
	// user_present and user_verified mirror the authenticator data flags.
	user_present  bool
	user_verified bool
	// rp_id_hash is the SHA-256 of the rp_id, as sent by the authenticator.
	rp_id_hash []u8
}

// AssertionOptions is the input of `verify_assertion`.
@[params]
pub struct AssertionOptions {
pub:
	// rp_id is the relying party identifier, e.g. "example.com". Its SHA-256
	// must equal the rpIdHash in the authenticator data.
	rp_id string
	// origins lists every accepted clientDataJSON origin, e.g.
	// ["https://example.com"]. Matching is exact, never a prefix match.
	origins []string
	// challenge is the unpadded base64url challenge that was sent to the
	// client. It must be non-empty and equal the clientDataJSON challenge.
	challenge string
	// client_data_json is the raw clientDataJSON bytes returned by the client.
	client_data_json []u8
	// authenticator_data is the raw authenticatorData bytes returned by the
	// client. The signature is checked over it.
	authenticator_data []u8
	// signature is the raw signature returned by the client.
	signature []u8
	// public_key is the credential public key stored at registration.
	public_key cose.Key
	// stored_sign_count is the sign count stored at registration or after the
	// previous assertion.
	stored_sign_count u32
	// require_user_verification rejects the ceremony when the UV flag is unset.
	require_user_verification bool
}

// AssertionResult is the verified output of `verify_assertion`.
pub struct AssertionResult {
pub:
	// sign_count is the signature counter sent in this assertion.
	sign_count u32
	// stored_sign_count is the counter the caller passed in.
	stored_sign_count u32
	// counter_regressed is true when sign_count is not greater than
	// stored_sign_count. The caller decides what that means: authenticators
	// that do not implement a counter always send 0.
	counter_regressed bool
	// possible_clone is the WebAuthn spec's clone signal: counter_regressed
	// while at least one of the two counters is non-zero. The caller decides
	// whether to reject the credential or just log it.
	possible_clone bool
	// user_present and user_verified mirror the authenticator data flags.
	user_present  bool
	user_verified bool
	// rp_id_hash is the SHA-256 of the rp_id, as sent by the authenticator.
	rp_id_hash []u8
}

// verify_rp_id checks that the authenticator data was produced for `rp_id`.
fn verify_rp_id(auth AuthenticatorData, rp_id string) ! {
	if rp_id == '' {
		return error('webauthn: rp_id is empty')
	}
	if auth.rp_id_hash != sha256.sum256(rp_id.bytes()) {
		return error('webauthn: rpIdHash does not match SHA-256 of rp_id "${rp_id}"')
	}
}

// verify_user_verification enforces the optional UV requirement. User
// presence is always required and is checked by the authenticator data parser.
fn verify_user_verification(auth AuthenticatorData, required bool) ! {
	if required && !auth.user_verified {
		return error('webauthn: user verification is required but the UV flag is not set')
	}
}

// verify_registration verifies a WebAuthn registration ceremony
// (`navigator.credentials.create`): clientDataJSON, the attestation object,
// the authenticator data and the attestation statement. It returns the new
// credential on success.
pub fn verify_registration(opts RegistrationOptions) !RegistrationResult {
	verify_client_data(opts.client_data_json, client_data_type_create, opts.challenge,
		opts.origins)!
	att := parse_attestation_object(opts.attestation_object)!
	auth := parse_authenticator_data(att.auth_data, true)!
	verify_rp_id(auth, opts.rp_id)!
	verify_user_verification(auth, opts.require_user_verification)!
	public_key := parse_credential_public_key(auth.credential_public_key)!
	algorithm := key_algorithm(public_key)!
	verify_attestation(att, public_key, algorithm, opts.client_data_json)!
	return RegistrationResult{
		credential_id:      auth.credential_id
		public_key:         public_key
		algorithm:          algorithm
		aaguid:             auth.aaguid
		sign_count:         auth.sign_count
		attestation_format: att.fmt
		user_present:       auth.user_present
		user_verified:      auth.user_verified
		rp_id_hash:         auth.rp_id_hash
	}
}

// verify_assertion verifies a WebAuthn authentication ceremony
// (`navigator.credentials.get`): clientDataJSON, the authenticator data and
// the signature over `authenticatorData || SHA256(clientDataJSON)` with the
// stored credential public key.
pub fn verify_assertion(opts AssertionOptions) !AssertionResult {
	verify_client_data(opts.client_data_json, client_data_type_get, opts.challenge,
		opts.origins)!
	auth := parse_authenticator_data(opts.authenticator_data, false)!
	verify_rp_id(auth, opts.rp_id)!
	verify_user_verification(auth, opts.require_user_verification)!
	client_data_hash := sha256.sum256(opts.client_data_json)
	mut signed := opts.authenticator_data.clone()
	signed << client_data_hash
	verify_credential_signature(opts.public_key, signed, opts.signature)!
	counter_regressed := auth.sign_count <= opts.stored_sign_count
	possible_clone := counter_regressed && (auth.sign_count != 0 || opts.stored_sign_count != 0)
	return AssertionResult{
		sign_count:        auth.sign_count
		stored_sign_count: opts.stored_sign_count
		counter_regressed: counter_regressed
		possible_clone:    possible_clone
		user_present:      auth.user_present
		user_verified:     auth.user_verified
		rp_id_hash:        auth.rp_id_hash
	}
}
